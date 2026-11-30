module Render.Server.Publish (
  publish
  , hashFile
  ) where

import Control.Monad (forM)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.Map as M
import qualified Data.Set as S
import Data.String.Interpolate
import Data.Text (Text)
import qualified Data.Text.Encoding as T
import Language.LSP.Protocol.Types (Int32)
import Render.Command
import Render.Protocol
import Render.Server.Env
import qualified Render.Xdelta as Xdelta
import System.Directory
import UnliftIO.STM


-- | Nothing when the output is unchanged
publish :: ServerEnv -> Task -> RenderResult -> [PageBox] -> [FilePath] -> Maybe Int32 -> Double -> IO (Maybe Text)
publish env task (RenderResult {..}) positions overlayPaths version ms = do
  resync <- atomically (swapTVar (taskResync task) False)
  lastOutput <- readTVarIO (taskLast task)
  encoded <- case lastOutput of
    Just (_, baseFiles) | not resync, baseFiles == resultFiles -> return Nothing
    Just (baseId, baseFiles) | not resync, length baseFiles == length resultFiles ->
      fmap (Just . (Just baseId,)) $ forM (zip resultFiles baseFiles) $ \((name, bytes), (_, baseBytes)) ->
        Xdelta.encode bytes baseBytes >>= \case
          Right patch -> return (name, EncodingXdelta3, patch, B.length bytes)
          Left err -> do
            logLine [i|xdelta3 failed on #{name}, sending it in full: #{err}|]
            return (name, EncodingFull, bytes, B.length bytes)
    _ -> return (Just (Nothing, [(name, EncodingFull, bytes, B.length bytes) | (name, bytes) <- resultFiles]))

  let diskDeps = filter (`notElem` (taskEntryPath task : overlayPaths)) resultDeps
  hashes <- M.fromList <$> mapM (\p -> (p,) <$> hashFile p) diskDeps
  atomically $ do
    writeTVar (taskDeps task) (S.fromList (taskEntryPath task : resultDeps))
    writeTVar (taskDepHashes task) hashes
  case encoded of
    Nothing -> return Nothing
    Just (baseId, files) -> do
      renderId <- atomically $ stateTVar (taskNextRenderId task) (\n -> (n, n + 1))
      atomically $ writeTVar (taskLast task) (Just (renderId, resultFiles))
      send env methodOutput $ OutputParams {
        outputTaskId = taskId task
        , outputRenderId = renderId
        , outputBaseRenderId = baseId
        , outputDocumentVersion = version
        , outputFiles = [OutputFile name encoding (T.decodeUtf8 (B64.encode bytes)) size | (name, encoding, bytes, size) <- files]
        , outputDeps = diskDeps
        , outputRenderMs = ms
        , outputTimings = resultTimings
        , outputPositions = case positions of { [] -> Nothing; ps -> Just ps }
        }
      let sentBytes = sum [B.length bytes | (_, _, bytes, _) <- files]
      let pages = case files of
            [_] -> "" :: Text
            _ -> [i| across #{length files} files|]
      return $ Just $ case baseId of
        Nothing -> [i|sent the full #{sentBytes}B output#{pages} as render #{renderId}|]
        Just _ -> [i|output changed, sent #{sentBytes}B of diffs#{pages} as render #{renderId}|]

hashFile :: FilePath -> IO (Maybe B.ByteString)
hashFile path = doesFileExist path >>= \case
  False -> return Nothing
  True -> Just . SHA256.hash <$> B.readFile path
