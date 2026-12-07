module Palaver.Content.Load (LoadedContent (..), loadContent, loadContentOptions) where

import Control.Monad (forM_, void)
import Control.Monad.IO.Class (liftIO)
import Data.Char (isSpace)
import Control.Monad.Trans.Except
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Palaver.GF.Resources
import Palaver.Content.Compile
import Palaver.Content.Course
import Palaver.Content.Curriculum (courses)

data LoadedContent = LoadedContent
    { loadedRegistry :: Registry, loadedCourses :: Map CourseId CompiledCourse
    }
loadContent :: GrammarPaths -> IO (Either Text LoadedContent)
loadContent paths = runExceptT $ do
    (registry,compiled) <- ExceptT (compileCatalogue paths courses)
    let table = Map.fromList [(courseId c,c) | c <- compiled]
    if length compiled /= Map.size table then throwE "Duplicate course ID" else pure ()
    forM_ compiled $ \course -> withExceptT ((unCourseId (courseId course) <> ": ") <>) $
        void (except (authoredTasks course))
    pure (LoadedContent registry table)

loadContentOptions :: [String] -> IO (Either Text (LoadedContent,[String]))
loadContentOptions args = runExceptT $ do
    paths <- liftIO loadGrammarPaths
    (selected, rest) <- except (grammarOptions paths args)
    content <- ExceptT (loadContent selected)
    pure (content, rest)

grammarOptions :: GrammarPaths -> [String] -> Either Text (GrammarPaths, [String])
grammarOptions paths [] = Right (paths, [])
grammarOptions paths ("--pgf":name:file:rest) = do
    key <- parseGrammarId (T.pack name)
    if all isSpace file
        then Left "Empty file path after --pgf"
        else grammarOptions (overrideGrammarPath key file paths) rest
grammarOptions _ ("--pgf":_) = Left "Expected --pgf GRAMMAR FILE"
grammarOptions paths (arg:rest) = do
    (selected, remaining) <- grammarOptions paths rest
    pure (selected, arg:remaining)
