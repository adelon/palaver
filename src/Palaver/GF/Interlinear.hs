module Palaver.GF.Interlinear (
    RawInterlinearCell (..),
    LexicalConceptRef (..),
    GrammarTag (..),
    GrammarTagGroup (..),
    DecodedInterlinearEnvelope (..),
    InterlinearCell (..),
    InterlinearUtterance (..),
    InterlinearError (..),
    decodeInterlinearEnvelope,
    normalizeGFText,
    resolveInterlinearUtterance,
    validateInterlinearUtterance,
    utteranceValue, cellSurface,
) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toUpper)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Palaver.GF.Grammar
import Control.Monad.Trans.Except
import Data.Aeson
import Data.Bifunctor (first)
import Palaver.GF.Types (GFExpr (..), RootCat (..))
import Palaver.Language (Language, languageTag)

data RawInterlinearCell
    = RawLexicalCell
        { rawTargetText :: !Text
        , rawConcept :: !LexicalConceptRef
        , rawInherentTags :: ![GrammarTag]
        , rawLexicalFormTags :: ![GrammarTagGroup]
        , rawMorphemeText :: !(Maybe Text)
        }
    | RawGrammarCell
        { rawTargetText :: !Text
        , rawGrammarFormTags :: !(NonEmpty GrammarTagGroup)
        }
    | RawPunctuationCell !Text
    deriving stock (Eq, Show)

data LexicalConceptRef = LexicalConceptRef
    { conceptRoot :: !RootCat
    , conceptExpr :: !GFExpr
    }
    deriving stock (Eq, Show)

newtype GrammarTag = GrammarTag {unGrammarTag :: Text}
    deriving stock (Eq, Ord, Show)

newtype GrammarTagGroup = GrammarTagGroup {unGrammarTagGroup :: NonEmpty GrammarTag}
    deriving stock (Eq, Show)

data DecodedInterlinearEnvelope
    = InterlinearUnsupported
    | InterlinearCells !(NonEmpty RawInterlinearCell)
    deriving stock (Eq, Show)

data LexicalFormat = Unsegmented | Segmented

data InterlinearCell
    = InterlinearLexicalWord
        { cellTargetText :: !Text
        , cellConcept :: !LexicalConceptRef
        , cellLearnerLemma :: !Text
        , cellInherentTags :: ![GrammarTag]
        , cellLexicalFormTags :: ![GrammarTagGroup]
        , cellMorphemeText :: !(Maybe Text)
        }
    | InterlinearGrammarWord
        { cellTargetText :: !Text
        , cellGrammarFormTags :: !(NonEmpty GrammarTagGroup)
        }
    | InterlinearPunctuation !Text
    deriving stock (Eq, Show)

data InterlinearUtterance = InterlinearUtterance
    { utteranceTargetLanguage :: !Language
    , utteranceLearnerLanguage :: !Language
    , utteranceTargetText :: !Text
    , utteranceNaturalTranslation :: !Text
    , utteranceCells :: !(NonEmpty InterlinearCell)
    }
    deriving stock (Eq, Show)

newtype InterlinearError = InterlinearError {unInterlinearError :: Text}
    deriving stock (Eq, Show)

decodeInterlinearEnvelope :: Text -> Either InterlinearError DecodedInterlinearEnvelope
decodeInterlinearEnvelope envelope
    | Text.length envelope > maxEnvelopeCharacters = failure "interlinear envelope exceeds the size bound"
    | length tokens > maxEnvelopeTokens = failure "interlinear envelope exceeds the token bound"
    | otherwise = case tokens of
        version : payload : rest
            | version `notElem` [markerV1, markerV2, markerV3] -> failure ("unknown interlinear wire version: " <> version)
            | payload == markerUnsupported -> do
                expect markerEnd rest >>= requireEnd
                pure InterlinearUnsupported
            | payload /= markerCells -> failure ("unknown interlinear payload marker: " <> payload)
            | version == markerV2 -> cells Unsegmented rest
            | version == markerV3 -> cells Segmented rest
            | otherwise -> failure "V1 interlinear envelopes cannot contain cells"
        [_] -> failure "interlinear envelope ends before its payload marker"
        [] -> failure "interlinear envelope is missing its wire version"
  where
    tokens = Text.words envelope
    cells format rest = do
        (items, trailing) <- parseCells format [] rest
        requireEnd trailing
        maybe (failure "interlinear CELLS payload must contain at least one cell")
            (pure . InterlinearCells) (NonEmpty.nonEmpty items)

parseCells :: LexicalFormat -> [RawInterlinearCell] -> [Text] -> Either InterlinearError ([RawInterlinearCell], [Text])
parseCells format reversed tokens
    | length reversed > maxCells = failure "interlinear envelope exceeds the cell bound"
    | otherwise =
        case tokens of
            marker : rest
                | marker == markerEnd -> pure (reverse reversed, rest)
                | marker == markerLex -> do
                    (cell, trailing) <- parseLexicalCell format rest
                    parseCells format (cell : reversed) trailing
                | marker == markerGrammar -> do
                    (cell, trailing) <- parseGrammarCell rest
                    parseCells format (cell : reversed) trailing
                | marker == markerPunct -> do
                    (punctuation, afterPunctuation) <- parseCode "punctuation" punctuationCodes rest
                    trailing <- expect markerCellEnd afterPunctuation
                    parseCells format (RawPunctuationCell punctuation : reversed) trailing
                | otherwise -> failure ("unknown interlinear cell marker: " <> marker)
            [] -> failure "interlinear CELLS payload is missing END"

parseLexicalCell :: LexicalFormat -> [Text] -> Either InterlinearError (RawInterlinearCell, [Text])
parseLexicalCell format tokens = do
    afterSurface <- expect markerSurface tokens
    (surfaceTokens, afterSurfaceField) <- takeSurfaceField afterSurface
    (morphemes, beforeRoot) <- case format of
        Segmented -> do
            afterMarker <- expect markerMorphemes afterSurfaceField
            (pieces, rest) <- takeSurfaceField afterMarker
            pure (Just (normalizeGFText (Text.unwords pieces)), rest)
        Unsegmented -> pure (Nothing, afterSurfaceField)
    afterRoot <- expect markerRoot beforeRoot
    (root, afterRootCode) <- parseCode "lexical root" rootCodes afterRoot
    afterExpr <- expect markerExpr afterRootCode
    (expr, afterExprValue) <- parseConstructor afterExpr
    afterInherent <- expect markerInherent afterExprValue
    (inherentTokens, afterInherentField) <- takeTagField "inherent tags" afterInherent
    inherentTags <- traverse parseTag inherentTokens
    afterForms <- expect markerForms afterInherentField
    (forms, afterFormsField) <- parseTagGroups afterForms
    trailing <- expect markerCellEnd afterFormsField
    traverse_ (validateMorphemes (length forms)) morphemes
    pure
        ( RawLexicalCell
            { rawTargetText = normalizeGFText (Text.unwords surfaceTokens)
            , rawConcept = LexicalConceptRef (RootCat root) expr
            , rawInherentTags = inherentTags
            , rawLexicalFormTags = forms
            , rawMorphemeText = morphemes
            }
        , trailing
        )

parseGrammarCell :: [Text] -> Either InterlinearError (RawInterlinearCell, [Text])
parseGrammarCell tokens = do
    afterSurface <- expect markerSurface tokens
    (surfaceTokens, afterSurfaceField) <- takeSurfaceField afterSurface
    afterForms <- expect markerForms afterSurfaceField
    (forms, afterFormsField) <- parseTagGroups afterForms
    formGroups <-
        maybe
            (failure "grammar-only interlinear cell requires at least one tag group")
            pure
            (NonEmpty.nonEmpty forms)
    trailing <- expect markerCellEnd afterFormsField
    pure
        ( RawGrammarCell
            { rawTargetText = normalizeGFText (Text.unwords surfaceTokens)
            , rawGrammarFormTags = formGroups
            }
        , trailing
        )

parseCode :: Text -> [(Text, Text)] -> [Text] -> Either InterlinearError (Text, [Text])
parseCode label codes tokens = case tokens of
    token : rest
        | Just value <- lookup token codes -> pure (value, rest)
        | otherwise -> failure ("unknown " <> label <> " marker: " <> token)
    [] -> failure ("missing " <> label <> " code")

parseConstructor :: [Text] -> Either InterlinearError (GFExpr, [Text])
parseConstructor tokens =
    case tokens of
        constructor : rest
            | constructor `Set.member` reservedMarkers -> failure "reserved marker used as a lexical constructor"
            | validConstructor constructor -> pure (GFExpr constructor, rest)
            | otherwise -> failure ("invalid nullary lexical constructor: " <> constructor)
        [] -> failure "lexical cell ends before its constructor"

parseTagGroups :: [Text] -> Either InterlinearError ([GrammarTagGroup], [Text])
parseTagGroups = go []
  where
    go reversed tokens =
        case tokens of
            marker : rest
                | marker == markerFieldEnd -> pure (reverse reversed, rest)
                | marker == markerGroup -> do
                    let (tagTokens, afterTags) = break (== markerGroupEnd) rest
                    whenEmpty tagTokens "grammar tag group must not be empty"
                    trailing <-
                        case afterTags of
                            _ : values -> pure values
                            [] -> failure "grammar tag group is missing GROUP_END"
                    tags <- traverse parseTag tagTokens
                    case NonEmpty.nonEmpty tags of
                        Nothing -> failure "grammar tag group must not be empty"
                        Just group -> go (GrammarTagGroup group : reversed) trailing
                | otherwise -> failure ("expected GROUP or FIELD_END in form tags, got " <> marker)
            [] -> failure "form tags are missing FIELD_END"

takeSurfaceField :: [Text] -> Either InterlinearError ([Text], [Text])
takeSurfaceField tokens = do
    let (surface, afterSurface) = break (== markerFieldEnd) tokens
    whenEmpty surface "interlinear surface field must not be empty"
    if length surface > maxSurfaceTokens
        then failure "interlinear surface field exceeds the token bound"
        else pure ()
    case filter (`Set.member` reservedMarkers) surface of
        marker : _ -> failure ("reserved marker collision in an interlinear surface: " <> marker)
        [] -> pure ()
    case afterSurface of
        _ : rest -> pure (surface, rest)
        [] -> failure "interlinear surface field is missing FIELD_END"

takeTagField :: Text -> [Text] -> Either InterlinearError ([Text], [Text])
takeTagField label tokens = do
    let (tags, afterTags) = break (== markerFieldEnd) tokens
    case filter (`Set.member` reservedMarkers) tags of
        marker : _ -> failure ("reserved marker collision in " <> label <> ": " <> marker)
        [] -> pure ()
    case afterTags of
        _ : rest -> pure (tags, rest)
        [] -> failure (label <> " is missing FIELD_END")

parseTag :: Text -> Either InterlinearError GrammarTag
parseTag tag
    | Text.length tag > maxTagCharacters = failure ("grammar tag is too long: " <> tag)
    | all validAtom atoms = pure (GrammarTag tag)
    | otherwise = failure ("invalid grammar tag: " <> tag)
  where
    atoms = Text.splitOn "." tag
    validAtom atom = not (Text.null atom) && Text.all (\character -> isAsciiUpper character || isDigit character) atom

validConstructor :: Text -> Bool
validConstructor constructor =
    Text.length constructor <= maxConstructorCharacters
        && case Text.uncons constructor of
            Just (initial, rest) -> validInitial initial && Text.all validRest rest
            Nothing -> False
  where
    validInitial character = isAsciiUpper character || isAsciiLower character
    validRest character = validInitial character || isDigit character || character == '_' || character == '\''

expect :: Text -> [Text] -> Either InterlinearError [Text]
expect wanted tokens =
    case tokens of
        actual : rest
            | actual == wanted -> pure rest
            | otherwise -> failure ("expected " <> wanted <> ", got " <> actual)
        [] -> failure ("expected " <> wanted <> ", got end of envelope")

requireEnd :: [Text] -> Either InterlinearError ()
requireEnd [] = pure ()
requireEnd trailing = failure ("trailing data after interlinear END: " <> Text.unwords trailing)

whenEmpty :: [a] -> Text -> Either InterlinearError ()
whenEmpty [] message = failure message
whenEmpty _ _ = pure ()

resolveInterlinearUtterance :: Grammar -> Profile -> Profile -> Profile -> CheckedExpr -> IO (Either InterlinearError InterlinearUtterance)
resolveInterlinearUtterance grammar target cue projection expr = runExceptT $ do
    fields <- native (linearizeFields grammar projection expr ["s","palaverInterlinear"])
    envelope <- except (maybe (failure "Missing interlinear envelope") decodeInterlinearEnvelope (lookup "palaverInterlinear" fields))
    raw <- case envelope of
        InterlinearUnsupported -> throwE (InterlinearError "The interlinear grammar doesn't support this expression")
        InterlinearCells cells -> pure cells
    ordinary <- normalizeGFText <$> native (linearizeChecked grammar target expr)
    translation <- normalizeGFText <$> native (linearizeChecked grammar cue expr)
    resolved <- traverse resolveCell raw
    targetLanguage <- except (first InterlinearError (naturalLanguage target))
    cueLanguage <- except (first InterlinearError (naturalLanguage cue))
    let cells = capitalizeCells resolved
        utterance = InterlinearUtterance targetLanguage cueLanguage ordinary translation cells
    surface <- except (maybe (failure "Missing interlinear surface") (Right . normalizeGFText) (lookup "s" fields))
    except (requireEqual "interlinear and ordinary target surfaces" ordinary surface)
    except (validateInterlinearUtterance utterance)
    pure utterance
  where
    native action = ExceptT (fmap (first InterlinearError) action)
    resolveCell (RawPunctuationCell punctuation) = pure (InterlinearPunctuation punctuation)
    resolveCell (RawGrammarCell surface forms) = pure (InterlinearGrammarWord surface forms)
    resolveCell (RawLexicalCell surface concept inherent forms morphemes) = do
        lexical <- except (first InterlinearError (checkExpression grammar (unGFExpr (conceptExpr concept))))
        except (requireEqual "interlinear lexical category" (unRootCat (conceptRoot concept)) (checkedCategory lexical))
        lemma <- normalizeGFText <$> native (linearizeChecked grammar cue lexical)
        pure (InterlinearLexicalWord surface concept lemma inherent forms morphemes)

capitalizeCells :: NonEmpty InterlinearCell -> NonEmpty InterlinearCell
capitalizeCells (firstCell :| rest) = capitalize firstCell :| go firstCell rest
  where
    capitalize cell = case cell of
        InterlinearLexicalWord{cellTargetText=surface} -> cell{cellTargetText=cap surface,cellMorphemeText=cap <$> cellMorphemeText cell}
        InterlinearGrammarWord{cellTargetText=surface} -> cell{cellTargetText=cap surface}
        InterlinearPunctuation{} -> cell
    cap = normalizeGFText . ("&| " <>)
    go _ [] = []
    go previous (cell:trailing) = (if endsSentence previous then capitalize cell else cell) : go cell trailing
    endsSentence (InterlinearPunctuation punctuation) = punctuation `Set.member` sentenceEndingPunctuation
    endsSentence _ = False

cellSurface :: InterlinearCell -> Text
cellSurface InterlinearLexicalWord{cellTargetText=surface} = surface
cellSurface InterlinearGrammarWord{cellTargetText=surface} = surface
cellSurface (InterlinearPunctuation punctuation) = punctuation

validateInterlinearUtterance :: InterlinearUtterance -> Either InterlinearError ()
validateInterlinearUtterance utterance = do
    requireNonBlank "target text" (utteranceTargetText utterance)
    requireNonBlank "natural translation" (utteranceNaturalTranslation utterance)
    traverse_ validateCell (utteranceCells utterance)
    requireEqual
        "stored interlinear cells and target text"
        (normalizeGFText (utteranceTargetText utterance))
        (normalizeGFText (Text.unwords (map cellSurface (NonEmpty.toList (utteranceCells utterance)))))
  where
    validateCell cell =
        case cell of
            InterlinearPunctuation punctuation ->
                if punctuation `Set.member` supportedPunctuation
                    then pure ()
                    else failure "unsupported punctuation in interlinear text"
            InterlinearGrammarWord surface forms -> do
                requireNonBlank "grammar-only cell surface" surface
                traverse_ validateGrammarTagGroup forms
            InterlinearLexicalWord surface concept lemma inherent forms morphemes -> do
                traverse_ (validateMorphemes (length forms)) morphemes
                requireNonBlank "lexical cell surface" surface
                requireNonBlank "lexical learner lemma" lemma
                validateConcept concept
                traverse_ validateGrammarTag inherent
                traverse_ validateGrammarTagGroup forms
    validateConcept (LexicalConceptRef (RootCat root) (GFExpr expression)) = do
        if root `Set.member` supportedRoots
            then pure ()
            else failure "interlinear lexical concept has an unsupported root"
        if validConstructor expression
            then pure ()
            else failure "interlinear lexical concept has an invalid constructor"
validateMorphemes :: Int -> Text -> Either InterlinearError ()
validateMorphemes suffixCount text = do
    let segments = Text.splitOn "-" text
    if length segments == suffixCount + 1 && all (not . Text.null . Text.strip) segments
        then pure ()
        else failure "morpheme segments and lexical gloss groups do not align"
    if all (not . Text.isInfixOf "Ø") (init segments) && (not (Text.isInfixOf "Ø" (last segments)) || last segments == "Ø")
        then pure ()
        else failure "zero morpheme must be a single final segment"

requireNonBlank :: Text -> Text -> Either InterlinearError ()
requireNonBlank label value =
    if Text.null (Text.strip value)
        then failure (label <> " is blank")
        else pure ()

validateGrammarTag :: GrammarTag -> Either InterlinearError ()
validateGrammarTag (GrammarTag tag) = () <$ parseTag tag

validateGrammarTagGroup :: GrammarTagGroup -> Either InterlinearError ()
validateGrammarTagGroup (GrammarTagGroup tags) = traverse_ validateGrammarTag tags

normalizeGFText :: Text -> Text
normalizeGFText = Text.strip . renderTokens False False [] . Text.words
  where
    renderTokens _ _ pieces [] = Text.concat (reverse pieces)
    renderTokens capitalize bind pieces (token : rest)
        | token == "&|" = renderTokens True bind pieces rest
        | token == "&+" = renderTokens capitalize True pieces rest
        | otherwise =
            let rendered = if capitalize then capitalizeInitial token else token
                separator
                    | null pieces = ""
                    | bind || closesPunctuation rendered = ""
                    | otherwise = " "
             in renderTokens False (opensPunctuation rendered) (rendered : separator : pieces) rest
    capitalizeInitial token =
        case Text.uncons token of
            Nothing -> token
            Just (initial, rest) -> Text.cons (toUpper initial) rest
    closesPunctuation token = token `Set.member` closingPunctuation
    opensPunctuation token = token `Set.member` openingPunctuation

requireEqual :: Text -> Text -> Text -> Either InterlinearError ()
requireEqual label expected actual
    | expected == actual = pure ()
    | otherwise = failure (label <> " disagree: expected ‘" <> expected <> "’, got ‘" <> actual <> "’")

failure :: Text -> Either InterlinearError a
failure = Left . InterlinearError

closingPunctuation, openingPunctuation, sentenceEndingPunctuation, supportedPunctuation, supportedRoots, reservedMarkers :: Set Text
closingPunctuation = Set.fromList [".", ",", ";", ":", "!", "?", ")", "]", "}"]
openingPunctuation = Set.fromList ["(", "[", "{"]
sentenceEndingPunctuation = Set.fromList [".", "!", "?"]
supportedPunctuation = Set.fromList (map snd punctuationCodes)
supportedRoots = Set.fromList (map snd rootCodes)
reservedMarkers = Set.fromList $
    [ markerV1, markerV2, markerV3, markerUnsupported, markerCells, markerEnd
    , markerLex, markerGrammar, markerPunct, markerSurface, markerMorphemes, markerFieldEnd
    , markerRoot, markerExpr, markerInherent, markerForms, markerGroup, markerGroupEnd, markerCellEnd ]
    <> map fst rootCodes <> map fst punctuationCodes

rootCodes, punctuationCodes :: [(Text, Text)]
rootCodes =
    [ (wire "N", "N"), (wire "A", "A"), (wire "V", "V"), (wire "V2_ROOT", "V2")
    , (markerV3, "V3"), (wire "V2V", "V2V"), (wire "VS", "VS"), (wire "ADV", "Adv")
    , (wire "CONJ", "Conj"), (wire "PRON", "Pron"), (wire "PREP", "Prep"), (wire "SUBJ", "Subj") ]
punctuationCodes =
    [ (wire "DOT", "."), (wire "COMMA", ","), (wire "SEMICOLON", ";")
    , (wire "COLON", ":"), (wire "BANG", "!"), (wire "QUESTION", "?") ]

wire :: Text -> Text
wire name = "__PALAVER_IL_" <> name <> "__"

markerV1, markerV2, markerV3, markerUnsupported, markerCells, markerEnd :: Text
markerLex, markerGrammar, markerPunct, markerSurface, markerMorphemes, markerFieldEnd :: Text
markerRoot, markerExpr, markerInherent, markerForms, markerGroup, markerGroupEnd, markerCellEnd :: Text
markerV1 = wire "V1"
markerV2 = wire "V2"
markerV3 = wire "V3"
markerMorphemes = wire "MORPHEMES"
markerUnsupported = wire "UNSUPPORTED"
markerCells = wire "CELLS"
markerEnd = wire "END"
markerLex = wire "LEX"
markerGrammar = wire "GRAMMAR"
markerPunct = wire "PUNCT"
markerSurface = wire "SURFACE"
markerFieldEnd = wire "FIELD_END"
markerRoot = wire "ROOT"
markerExpr = wire "EXPR"
markerInherent = wire "INHERENT"
markerForms = wire "FORMS"
markerGroup = wire "GROUP"
markerGroupEnd = wire "GROUP_END"
markerCellEnd = wire "CELL_END"

maxEnvelopeCharacters, maxEnvelopeTokens, maxCells, maxSurfaceTokens, maxTagCharacters, maxConstructorCharacters :: Int
maxEnvelopeCharacters = 65536
maxEnvelopeTokens = 4096
maxCells = 128
maxSurfaceTokens = 64
maxTagCharacters = 32
maxConstructorCharacters = 128

utteranceValue :: InterlinearUtterance -> Value
utteranceValue utterance = object
    ["target" .= languageTag (utteranceTargetLanguage utterance),"cue" .= languageTag (utteranceLearnerLanguage utterance)
    ,"text" .= utteranceTargetText utterance,"translation" .= utteranceNaturalTranslation utterance
    ,"cells" .= map cellValue (NonEmpty.toList (utteranceCells utterance))]
  where
    cellValue cell = object (["surface" .= cellSurface cell] <> case cell of
        InterlinearPunctuation{} -> ["kind" .= ("punctuation" :: Text)]
        InterlinearGrammarWord _ forms -> ["kind" .= ("grammar" :: Text),"forms" .= map groupValue (NonEmpty.toList forms)]
        InterlinearLexicalWord _ concept lemma inherent forms morphemes ->
            ["kind" .= ("lexical" :: Text),"root" .= unRootCat (conceptRoot concept),"expression" .= unGFExpr (conceptExpr concept)
            ,"lemma" .= lemma,"inherent" .= map unGrammarTag inherent,"forms" .= map groupValue forms,"morphemes" .= morphemes])
    groupValue = map unGrammarTag . NonEmpty.toList . unGrammarTagGroup
