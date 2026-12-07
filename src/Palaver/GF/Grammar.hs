module Palaver.GF.Grammar (
    Grammar, CheckedExpr, Profile, SurfaceCodec (..), PresentationRole (..),
    loadGrammar, grammarFingerprint, grammarPGF, profile, profileName, profilePresentation,
    naturalLanguage, profileRole, profileCodec, checkedText, checkedCategory, checkExpression,
    definiteNoun, indefiniteNoun, predicateAdjective,
    referenceForms, linearizeChecked, linearizeFields, recognizeChecked, expressionSpan, expressionTemplate,
    encodeSurface,
) where

import Control.DeepSeq (NFData, force)
import Control.Exception (displayException, evaluate)
import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (isPrefixOf, nub, sort)
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.Exception (trySynchronous)
import Palaver.GF.BracketSpan (TokenSpan (..), detectSpanInBracketed)
import Palaver.Language (Language)
import Palaver.GF.Presentation
import Palaver.GF.Input (prepareInput, unlexGF)
import Palaver.GF.Types (GFRecognition (..), GFRejection (..), GFRecognitionLimit (..), GFError (..))
import Palaver.Version.Hash (hashBytesHex)
import PGF qualified
import System.Timeout (timeout)
import Text.PrettyPrint (render)

data Grammar = Grammar {grammarFingerprint :: !Text, grammarPGF :: PGF.PGF}
data CheckedExpr = CheckedExpr !Text PGF.Expr PGF.Type
    deriving stock (Eq, Show)
data Profile = Profile
    { profileGrammarFingerprint :: !Text
    , profileName :: !Text
    , profilePresentation :: !Presentation
    } deriving stock (Eq, Ord, Show)

loadGrammar :: FilePath -> IO (Either Text Grammar)
loadGrammar path = do
    result <- trySynchronous $ do
        bytes <- BS.readFile path
        let pgf = PGF.parsePGF (BL.fromStrict bytes)
        -- Force GF's lazily built linearization indexes now; otherwise the
        -- first linearization per language builds them inside its timeout.
        _ <- evaluate (force [(PGF.showLanguage language, map PGF.showCId (PGF.missingLins pgf language))
            | language <- PGF.languages pgf])
        pure (Grammar (hashBytesHex bytes) pgf)
    pure (first (T.pack . displayException) result)

naturalLanguage :: Profile -> Either Text Language
naturalLanguage p = case profilePresentation p of
    Natural language -> Right language
    other -> Left ("Expected natural language, got " <> presentationTag other)

profileRole :: Profile -> PresentationRole
profileRole = presentationRole . profilePresentation

profileCodec :: Profile -> SurfaceCodec
profileCodec = presentationCodec . profilePresentation

profile :: Grammar -> Text -> Presentation -> Either Text Profile
profile grammar name presentation
    | PGF.mkCId (T.unpack name) `elem` PGF.languages (grammarPGF grammar) =
        Right (Profile (grammarFingerprint grammar) name presentation)
    | otherwise = Left ("Unknown concrete: " <> name)

checkExpression :: Grammar -> Text -> Either Text CheckedExpr
checkExpression grammar source = readExpression source >>= checkTree grammar

readExpression :: Text -> Either Text PGF.Expr
readExpression source = maybe (Left ("Invalid GF expression: " <> source)) Right (PGF.readExpr (T.unpack source))

checkTree :: Grammar -> PGF.Expr -> Either Text CheckedExpr
checkTree grammar raw = do
    (checked, typ) <- first (T.pack . render . PGF.ppTcError) (PGF.inferExpr (grammarPGF grammar) raw)
    let (arguments, _, indices) = PGF.unType typ
    if not (null arguments && null indices) || not (closed checked)
        then Left ("Expected a closed, fully applied expression: " <> T.pack (PGF.showExpr [] raw))
        else Right (CheckedExpr (grammarFingerprint grammar) checked typ)
  where
    closed expr = case PGF.unApp expr of
        Just (_, args) -> all closed args
        Nothing -> False

definiteNoun, indefiniteNoun :: Grammar -> CheckedExpr -> Either Text CheckedExpr
definiteNoun grammar noun = utterance grammar "DefN_Utt" [noun]
indefiniteNoun grammar noun = utterance grammar "IndefN_Utt" [noun]

predicateAdjective :: Grammar -> CheckedExpr -> CheckedExpr -> Either Text CheckedExpr
predicateAdjective grammar noun adjective = utterance grammar "PredA_Utt" [noun,adjective]

utterance :: Grammar -> String -> [CheckedExpr] -> Either Text CheckedExpr
utterance grammar constructor arguments = do
    trees <- traverse subtree arguments
    result <- checkTree grammar (PGF.mkApp (PGF.mkCId constructor) trees)
    unless (checkedCategory result == "Utt") (Left "Expected an utterance")
    pure result
  where
    subtree (CheckedExpr fingerprint tree _)
        | grammarFingerprint grammar == fingerprint = Right tree
        | otherwise = Left "GF constituent belongs to another grammar"

checkedText :: CheckedExpr -> Text
checkedText (CheckedExpr _ expr _) = T.pack (PGF.showExpr [] expr)
checkedCategory :: CheckedExpr -> Text
checkedCategory (CheckedExpr _ _ typ) = let (_, cat, _) = PGF.unType typ in T.pack (PGF.showCId cat)
encodeSurface :: SurfaceCodec -> Text -> Text
encodeSurface codec = prepareInput . case codec of
    SpacedText -> unlexGF
    HanCharacters -> T.concat . T.words . unlexGF
encodeInput :: SurfaceCodec -> Text -> Text
encodeInput SpacedText = prepareInput
encodeInput HanCharacters = T.unwords . map T.singleton . T.unpack . encodeSurface HanCharacters

checkGrammarInputs :: Grammar -> Profile -> CheckedExpr -> Either Text (PGF.Language, PGF.Expr, PGF.Type)
checkGrammarInputs grammar presentation (CheckedExpr exprFingerprint expr typ)
    | exprFingerprint /= grammarFingerprint grammar || profileGrammarFingerprint presentation /= exprFingerprint = Left "GF expression/profile belongs to another grammar"
    | otherwise = Right (PGF.mkCId (T.unpack (profileName presentation)), expr, typ)

bounded :: NFData a => Either Text a -> IO (Either Text a)
bounded value = do
    result <- trySynchronous (timeout 1000000 (evaluate (force value)))
    pure $ case result of
        Left exception -> Left ("GF evaluation failed: " <> T.pack (displayException exception))
        Right Nothing -> Left "GF evaluation exceeded its time limit"
        Right (Just answer) -> answer

referenceForms :: Grammar -> Profile -> CheckedExpr -> IO (Either Text [Text])
referenceForms grammar presentation checked = bounded $
    sort . nub . map fst <$> surfaceVariants grammar presentation checked

surfaceVariants :: Grammar -> Profile -> CheckedExpr -> Either Text [(Text,[PGF.BracketedString])]
surfaceVariants grammar presentation checked = do
    (language, expr, _) <- checkGrammarInputs grammar presentation checked
    let pgf = grammarPGF grammar
        missing = filter (`elem` PGF.missingLins pgf language) (PGF.exprFunctions expr)
    unless (null missing) (Left ("Missing linearizations: " <> T.pack (show missing)))
    let variants = [(renderTokens (profileCodec presentation) (concatMap PGF.flattenBracketedString nodes),nodes)
                   | nodes <- take 33 (PGF.bracketedLinearizeAll pgf language expr)]
        invalid (surface,_) = T.null (T.strip surface) || any (`T.isInfixOf` surface) ["nonExist","NONEXIST","[","]"]
    unless (length variants <= 32) (Left "More than 32 reference alternatives")
    unless (not (null variants) && not (any invalid variants)) (Left ("Unavailable reference: " <> checkedText checked <> " in " <> profileName presentation))
    pure variants

renderTokens :: SurfaceCodec -> [String] -> Text
renderTokens codec = encodeSurface codec . T.pack . unwords

linearizeChecked :: Grammar -> Profile -> CheckedExpr -> IO (Either Text Text)
linearizeChecked grammar presentation expr = do
    forms <- referenceForms grammar presentation expr
    pure $ forms >>= \values -> case values of
        x:_ -> Right x
        [] -> Left "GF reference invariant: empty forms"

recognizeChecked :: Grammar -> Profile -> CheckedExpr -> Text -> IO (Either Text GFRecognition)
recognizeChecked grammar presentation checked input
    | T.length input > 512 = pure (Right (InputRejected FailedToParse))
    | otherwise = do
        result <- trySynchronous (timeout 500000 (evaluate (force answer)))
        pure $ case result of
            Left exception -> Left (T.pack (displayException exception))
            Right Nothing -> Right (RecognitionLimited TimeLimit)
            Right (Just found) -> found
  where
    answer = do
        (language, expected, typ) <- checkGrammarInputs grammar presentation checked
        case fst (PGF.parse_ (grammarPGF grammar) language typ Nothing (T.unpack (encodeInput (profileCodec presentation) input))) of
            PGF.ParseFailed _ -> Right (InputRejected FailedToParse)
            PGF.ParseIncomplete -> Right (InputRejected IncompleteInput)
            PGF.TypeError _ -> Left "GF recognition returned no type-correct interpretation"
            PGF.ParseOk trees -> scan 64 expected trees
    scan :: Int -> PGF.Expr -> [PGF.Expr] -> Either Text GFRecognition
    scan _ _ [] = Right OtherInterpretations
    scan 0 _ (_:_) = Right (RecognitionLimited TreeLimit)
    scan n expected (x:xs) | x == expected = Right ExpectedTreeFound
                           | otherwise = scan (n-1) expected xs

-- Use the displayed reference and require every bracketing of it to agree.
expressionSpan :: Grammar -> Profile -> CheckedExpr -> CheckedExpr -> IO (Either Text (Text,TokenSpan))
expressionSpan grammar presentation whole part = bounded $ do
    unless (profileCodec presentation == SpacedText) (Left "Focus requires a spaced-text profile")
    (_,target,_) <- checkGrammarInputs grammar presentation part
    variants <- surfaceVariants grammar presentation whole
    case sort (nub (map fst variants)) of
        [] -> Left "No surface for focus"
        shown:_ -> do
            spans <- traverse (focus shown target) [nodes | (text,nodes) <- variants, text == shown]
            case nub spans of
                [span'] -> Right (shown,span')
                _ -> Left "Inconsistent focus boundaries for the displayed reference"
  where
    focus shown target nodes = do
        TokenSpan start end <- first unGFError (detectSpanInBracketed target nodes)
        let leaves = concatMap PGF.flattenBracketedString nodes
            wordsBefore n = T.words (renderTokens SpacedText (take n leaves))
            before = wordsBefore start
            through = wordsBefore end
            displayed = T.words shown
        unless (before `isPrefixOf` displayed && through `isPrefixOf` displayed && length before < length through)
            (Left "Focus does not cover complete displayed words")
        pure (TokenSpan (length before) (length through))

linearizeFields :: Grammar -> Profile -> CheckedExpr -> [Text] -> IO (Either Text [(Text,Text)])
linearizeFields grammar presentation checked names = bounded $ do
    (language,expr,_) <- checkGrammarInputs grammar presentation checked
    table <- case take 2 (PGF.tabularLinearizes (grammarPGF grammar) language expr) of
        [single] -> Right single
        _ -> Left "Expected exactly one GF linearization table"
    traverse (\name -> case [T.pack value | (field,value) <- table,T.pack field == name] of
        [value] -> Right (name,value)
        _ -> Left ("Missing or repeated GF field: " <> name)) names

-- Parse a GF tree that contains exactly one ?, e.g. "SpatialNP_Adv ? (DefNP sauna_N)".
-- The returned function fills the ? with an answer expression and type-checks the result.
expressionTemplate :: Grammar -> Text -> Either Text (Text -> Either Text CheckedExpr)
expressionTemplate grammar source = do
    tree <- readExpression source
    (holes, fill) <- template tree
    unless (holes == (1 :: Int)) (Left "Expected exactly one ? in GF template")
    pure (\answer -> readExpression answer >>= checkTree grammar . fill)
  where
    template node
        | node == PGF.mkMeta 0 = Right (1, id)
        | Just (fun, args) <- PGF.unApp node, node == PGF.mkApp fun args = do
            children <- traverse template args
            pure (sum (map fst children), \answer -> PGF.mkApp fun [fill answer | (_, fill) <- children])
        | otherwise = Left "Expected a GF application or a bare ? in template"
