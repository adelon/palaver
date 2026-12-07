module Palaver.GF.Resources (
    GrammarId (..), grammarIdText, parseGrammarId,
    GrammarPaths, grammarPathsFromEnvironment, loadGrammarPaths, grammarPath, overrideGrammarPath,
    Registry, loadRegistry, registryGrammar, registryProfile,
    artifactReport, artifactSemantics, artifactFingerprints,
    GrammarRequest (..), resolveRequests, preparedReferences, preparedSurface,
) where

import Control.Monad.Trans.Except
import Data.Aeson (Value, object, (.=))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.GF.Presentation
import Palaver.Language
import Palaver.GF.Grammar
import System.Environment (getEnvironment)
import System.FilePath ((</>))

data GrammarId = LearningGrammar | ResponseGrammar | AddressGrammar | EverydayGrammar | StoryGrammar
    deriving stock (Bounded, Enum, Eq, Ord, Show)

grammarIdText :: GrammarId -> Text
grammarIdText LearningGrammar = "learning"
grammarIdText ResponseGrammar = "response"
grammarIdText AddressGrammar = "address"
grammarIdText EverydayGrammar = "everyday"
grammarIdText StoryGrammar = "stories"

parseGrammarId :: Text -> Either Text GrammarId
parseGrammarId name = maybe (Left ("Unknown grammar: " <> name)) Right
    (lookup name [(grammarIdText key,key) | key <- [minBound .. maxBound]])

data GrammarPaths = GrammarPaths FilePath (Map GrammarId FilePath)
    deriving stock (Eq, Show)

grammarPathsFromEnvironment :: [(String, String)] -> GrammarPaths
grammarPathsFromEnvironment environment = GrammarPaths directory Map.empty
  where
    directory = case lookup "GF_BUILD_DIR" environment of
        Just dir | not (null dir) -> dir
        _ -> "build/gf"

loadGrammarPaths :: IO GrammarPaths
loadGrammarPaths = grammarPathsFromEnvironment <$> getEnvironment

grammarPath :: GrammarPaths -> GrammarId -> FilePath
grammarPath (GrammarPaths directory overrides) key =
    Map.findWithDefault (directory </> filename) key overrides
  where
    filename = case key of
        LearningGrammar -> "PalaverLexicon.pgf"
        ResponseGrammar -> "PalaverResponse.pgf"
        AddressGrammar -> "PalaverAddress.pgf"
        EverydayGrammar -> "PalaverEveryday.pgf"
        StoryGrammar -> "PalaverStories.pgf"

overrideGrammarPath :: GrammarId -> FilePath -> GrammarPaths -> GrammarPaths
overrideGrammarPath key path (GrammarPaths directory overrides) =
    GrammarPaths directory (Map.insert key path overrides)

data Artifact = Artifact FilePath Grammar (Map Presentation Profile)
data Registry = Registry (Map GrammarId Artifact) (Map GrammarRequest [Text])
data GrammarRequest = GrammarRequest GrammarId Presentation Text
    deriving stock (Eq, Ord, Show)

loadRegistry :: GrammarPaths -> Set GrammarId -> IO (Either Text Registry)
loadRegistry paths required = runExceptT $ do
    artifacts <- Map.fromList <$> traverse load (Set.toAscList required)
    pure (Registry artifacts Map.empty)
  where
    load key = withExceptT ((grammarIdText key <> " (" <> T.pack path <> "): ") <>) $ do
        grammar <- ExceptT (loadGrammar path)
        profiles <- except (Map.fromList <$> traverse (\(language,name) ->
            (language,) <$> profile grammar name language) (profileDeclarations key))
        pure (key,Artifact path grammar profiles)
      where path = grammarPath paths key

profileDeclarations :: GrammarId -> [(Presentation,Text)]
profileDeclarations key = [(p,prefix <> concreteSuffix p) | p <- presentations]
  where
    ordinary = map Natural selectorLanguages
    (prefix,presentations) = case key of
        LearningGrammar -> ("PalaverLexicon",ordinary <> [SwedishEnglishGloss,MandarinPinyin])
        ResponseGrammar -> ("PalaverResponse",ordinary <> [MandarinPinyin])
        AddressGrammar -> ("PalaverAddress",map Natural [English,German,French])
        EverydayGrammar -> ("PalaverEveryday",ordinary <> [MandarinPinyin])
        StoryGrammar -> ("PalaverCourse",ordinary <> [EnglishInterlinear,FinnishInterlinear])

artifact :: Registry -> GrammarId -> Either Text Artifact
artifact (Registry table _) key = maybe (Left ("Grammar not loaded: " <> grammarIdText key)) Right (Map.lookup key table)
registryGrammar :: Registry -> GrammarId -> Either Text Grammar
registryGrammar registry key = do Artifact _ grammar _ <- artifact registry key; pure grammar
registryProfile :: Registry -> GrammarId -> Presentation -> Either Text Profile
registryProfile registry key language = do
    Artifact _ _ profiles <- artifact registry key
    maybe (Left ("Missing profile: " <> grammarIdText key <> "/" <> presentationTag language)) Right (Map.lookup language profiles)

artifactReport :: Registry -> [Value]
artifactReport (Registry table _) = [object
    ["id" .= grammarIdText key,"path" .= path,"fingerprint" .= grammarFingerprint grammar
    ,"profiles" .= [profileValue language p | (language,p) <- Map.toAscList profiles]]
    | (key,Artifact path grammar profiles) <- Map.toAscList table]

artifactFingerprints :: Registry -> [(Text,Text)]
artifactFingerprints (Registry table _) =
    [(grammarIdText key,grammarFingerprint grammar) | (key,Artifact _ grammar _) <- Map.toAscList table]

artifactSemantics :: Registry -> [Value]
artifactSemantics (Registry table _) = [object
    ["id" .= grammarIdText key,"fingerprint" .= grammarFingerprint grammar
    ,"profiles" .= [profileValue language p | (language,p) <- Map.toAscList profiles]]
    | (key,Artifact _ grammar profiles) <- Map.toAscList table]
profileValue :: Presentation -> Profile -> Value
profileValue language p = object
    ["language" .= presentationTag language,"concrete" .= profileName p
    ,"role" .= (case profileRole p of NaturalText -> "natural"; Pronunciation -> "pronunciation"; Interlinear -> "interlinear"; Gloss -> "gloss" :: Text)
    ,"codec" .= (case profileCodec p of SpacedText -> "spaced"; HanCharacters -> "han" :: Text)]

resolveRequests :: Registry -> Set GrammarRequest -> IO (Either Text Registry)
resolveRequests registry@(Registry artifacts cached) requests = runExceptT $ do
    values <- traverse resolve (Set.toAscList (Set.difference requests (Map.keysSet cached)))
    pure (Registry artifacts (Map.union cached (Map.fromList values)))
  where
    resolve request@(GrammarRequest grammarId language source) = withExceptT ((requestLabel request <> ": ") <>) $ do
        grammar <- except (registryGrammar registry grammarId)
        presentation <- except (registryProfile registry grammarId language)
        expr <- except (checkExpression grammar source)
        forms <- ExceptT (referenceForms grammar presentation expr)
        pure (request,forms)

requestLabel :: GrammarRequest -> Text
requestLabel (GrammarRequest grammarId language expr) = grammarIdText grammarId <> "/" <> presentationTag language <> " (" <> expr <> ")"

preparedReferences :: Registry -> GrammarRequest -> Either Text [Text]
preparedReferences (Registry _ cached) request = maybe (Left ("Undeclared GF request: " <> requestLabel request)) Right (Map.lookup request cached)
preparedSurface :: Registry -> GrammarRequest -> Either Text Text
preparedSurface registry request = do
    forms <- preparedReferences registry request
    case forms of value:_ -> Right value; [] -> Left "Empty prepared reference"
