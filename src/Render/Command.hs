module Render.Command (
  Programs(..)
  , RenderRequest(..)
  , RenderResult(..)
  , RenderFailure(..)
  , render
  , prepareWorkDir
  , mapDeps
  , locate
  , sourceAt
  , workPathFor
  ) where

import Control.Monad (forM, forM_, unless)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.IORef
import Data.List (isPrefixOf, nub, sortOn)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.String.Interpolate
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Data.Time
import Render.Process
import Render.Protocol (LogStream(..), PageBox(..), Timing(..))
import System.Directory
import System.Environment (getEnvironment)
import System.Exit
import System.FilePath
import System.IO (hClose)
import Text.Read (readMaybe)
import UnliftIO (Exception, throwIO)
import UnliftIO.Temporary (withTempFile)


data Programs = Programs {
  programRender :: FilePath
  , programSettle :: Maybe FilePath
  , programLocate :: Maybe FilePath
  }

data RenderRequest = RenderRequest {
  requestEntryPath :: FilePath
  , requestEntryText :: Text
  , requestOverlays :: [(FilePath, Text)]
  , requestWorkDir :: FilePath
  , requestOptions :: Map Text Text
  , requestSettle :: Bool
  -- | Fixed, so unchanged input gives unchanged bytes
  , requestEpoch :: Integer
  , requestLog :: LogStream -> Text -> IO ()
  }

data RenderResult = RenderResult {
  -- | One file, or one per page in page order
  resultFiles :: [(Text, ByteString)]
  , resultDeps :: [FilePath]
  , resultTimings :: [Timing]
  }

data RenderFailure = RenderFailure {
  failureExitCode :: Int
  , failureMessage :: Text
  } deriving (Show)
instance Exception RenderFailure

render :: Programs -> RenderRequest -> IO RenderResult
render cmd req@(RenderRequest {..}) = do
  prepareWorkDir req
  let exe = case requestSettle of
        True -> fromMaybe (programRender cmd) (programSettle cmd)
        False -> programRender cmd
  let job = dropExtension (takeFileName requestEntryPath)
  let format = T.unpack (fromMaybe "" (M.lookup "format" requestOptions))
  let output = requestWorkDir </> "out" </> job <.> format
  let pagesDir = requestWorkDir </> "pages"
  let depsFile = requestWorkDir </> "deps"
  doesFileExist depsFile >>= \case
    True -> removeFile depsFile
    False -> return ()
  doesDirectoryExist pagesDir >>= \case
    True -> removeDirectoryRecursive pagesDir
    False -> return ()
  createDirectoryIfMissing True pagesDir
  let vars = [
        ("RENDER_PHASE", case requestSettle of { True -> "settle"; False -> "quick" })
        , ("RENDER_DOCUMENT", requestEntryPath)
        , ("RENDER_ENTRY", requestWorkDir </> "src" </> takeFileName requestEntryPath)
        , ("RENDER_JOB", job)
        , ("RENDER_FORMAT", format)
        , ("RENDER_OUTPUT", output)
        , ("RENDER_WORK", requestWorkDir)
        , ("RENDER_SRC", requestWorkDir </> "src")
        , ("RENDER_OVERLAY", requestWorkDir </> "overlay")
        , ("RENDER_OUT", requestWorkDir </> "out")
        , ("RENDER_PAGES", pagesDir)
        , ("RENDER_DEPS", depsFile)
        , ("RENDER_EPOCH", show requestEpoch)
        ] <> [("RENDER_OPT_" <> T.unpack k, T.unpack v) | (k, v) <- M.toList requestOptions]
  env <- (vars <>) . filter ((`notElem` map fst vars) . fst) <$> getEnvironment

  let entryDir = takeDirectory requestEntryPath
  start <- getCurrentTime
  code <- runCapturing entryDir env exe [] $ \isOut line -> requestLog (logStream isOut) line
  end <- getCurrentTime
  let ms = realToFrac (diffUTCTime end start) * 1000 :: Double
  let name = takeFileName exe

  case code of
    ExitFailure n -> throwIO (RenderFailure n [i|#{name} exited with code #{n}|])
    ExitSuccess -> return ()
  pages <- sortOn (\p -> (length p, p)) <$> listDirectory pagesDir
  files <- case pages of
    [] -> doesFileExist output >>= \case
      True -> (\bytes -> [(T.pack (job <.> format), bytes)]) <$> B.readFile output
      False -> throwIO (RenderFailure 1 [i|#{name} exited with code 0 but wrote no #{output}|])
    _ -> forM pages $ \page -> (T.pack page,) <$> B.readFile (pagesDir </> page)
  deps <- doesFileExist depsFile >>= \case
    True -> map T.unpack . filter (not . T.null) . T.lines <$> T.readFile depsFile
    False -> return []
  return RenderResult {
    resultFiles = files
    , resultDeps = mapDeps entryDir requestEntryPath requestWorkDir deps
    , resultTimings = [Timing (T.pack name) ms]
    }

logStream :: Bool -> LogStream
logStream = \case
  True -> LogStdout
  False -> LogStderr

prepareWorkDir :: RenderRequest -> IO ()
prepareWorkDir (RenderRequest {..}) = do
  let srcDir = requestWorkDir </> "src"
  forM_ [srcDir, requestWorkDir </> "out"] (createDirectoryIfMissing True)
  T.writeFile (srcDir </> takeFileName requestEntryPath) requestEntryText

  let overlayDir = requestWorkDir </> "overlay"
  doesDirectoryExist overlayDir >>= \case
    True -> removeDirectoryRecursive overlayDir
    False -> return ()
  createDirectoryIfMissing True overlayDir
  forM_ requestOverlays $ \(path, text) -> do
    let rel = makeRelative (takeDirectory requestEntryPath) path
    unless (isAbsolute rel || ".." `isPrefixOf` rel) $ do
      createDirectoryIfMissing True (takeDirectory (overlayDir </> rel))
      T.writeFile (overlayDir </> rel) text

-- | Work directory copies map back to their documents; other work files and the store are dropped
mapDeps :: FilePath -> FilePath -> FilePath -> [FilePath] -> [FilePath]
mapDeps entryDir entryPath workDir = nub . concatMap (classify . normalise . absolute)
  where
    srcDir = normalise (workDir </> "src")
    overlayDir = normalise (workDir </> "overlay")

    absolute p = case isAbsolute p of
      True -> p
      False -> entryDir </> p

    classify p
      | "/nix/store" `isPrefixOf` p = []
      | srcDir `isPrefixOf` p = [entryPath]
      | overlayDir `isPrefixOf` p = [entryDir </> makeRelative overlayDir p]
      | normalise workDir `isPrefixOf` p = []
      | otherwise = [p]

locate :: FilePath -> FilePath -> FilePath -> Text -> FilePath -> Int -> Int -> IO (Either Text [PageBox])
locate exe entryPath workDir format source line column =
  fmap (mapMaybe parseBox) <$> runLocate exe entryPath workDir format [
    ("RENDER_QUERY", "forward")
    , ("RENDER_SOURCE", source)
    , ("RENDER_LINE", show line)
    , ("RENDER_COLUMN", show column)
    ]
  where
    parseBox t = case words (T.unpack t) of
      [page, left, top, width, height] -> PageBox <$> readMaybe page <*> readMaybe left <*> readMaybe top <*> readMaybe width <*> readMaybe height
      _ -> Nothing

sourceAt :: FilePath -> FilePath -> FilePath -> Text -> Int -> Double -> Double -> IO (Either Text (Maybe (FilePath, Int, Int)))
sourceAt exe entryPath workDir format page x y =
  fmap (listToMaybe . mapMaybe parseSource) <$> runLocate exe entryPath workDir format [
    ("RENDER_QUERY", "inverse")
    , ("RENDER_PAGE", show page)
    , ("RENDER_X", show x)
    , ("RENDER_Y", show y)
    ]
  where
    parseSource t = do
      let (line, rest) = T.breakOn " " (T.strip t)
      let (column, path) = T.breakOn " " (T.stripStart rest)
      line' <- readMaybe (T.unpack line)
      column' <- readMaybe (T.unpack column)
      source <- case T.stripStart path of
        "" -> Nothing
        p -> listToMaybe (mapDeps (takeDirectory entryPath) entryPath workDir [T.unpack p])
      return (source, line', column')

runLocate :: FilePath -> FilePath -> FilePath -> Text -> [(String, String)] -> IO (Either Text [Text])
runLocate exe entryPath workDir format query = withTempFile workDir "located" $ \resultFile h -> do
  hClose h
  let job = dropExtension (takeFileName entryPath)
  let vars = [
        ("RENDER_DOCUMENT", entryPath)
        , ("RENDER_JOB", job)
        , ("RENDER_FORMAT", T.unpack format)
        , ("RENDER_OUTPUT", workDir </> "out" </> job <.> T.unpack format)
        , ("RENDER_WORK", workDir)
        , ("RENDER_OUT", workDir </> "out")
        , ("RENDER_PAGES", workDir </> "pages")
        , ("RENDER_RESULT", resultFile)
        ] <> query
  env <- (vars <>) . filter ((`notElem` map fst vars) . fst) <$> getEnvironment
  logs <- newIORef []
  code <- runCapturing (takeDirectory entryPath) env exe [] $ \_ line -> modifyIORef' logs (line :)
  case code of
    ExitFailure n -> do
      lastLines <- reverse . take 5 <$> readIORef logs
      return (Left [i|#{takeFileName exe} exited with code #{n}: #{T.intercalate " / " lastLines}|])
    ExitSuccess -> Right . filter (not . T.null) . T.lines <$> T.readFile resultFile

workPathFor :: FilePath -> FilePath -> FilePath -> IO FilePath
workPathFor entryPath workDir path
  | path == entryPath = return (workDir </> "src" </> takeFileName entryPath)
  | isAbsolute rel || ".." `isPrefixOf` rel = return path
  | otherwise = doesFileExist overlay >>= \case
      True -> return overlay
      False -> return path
  where
    rel = makeRelative (takeDirectory entryPath) path
    overlay = workDir </> "overlay" </> rel
