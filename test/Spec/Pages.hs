module Spec.Pages (tests, main) where

import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString.Char8 as BC
import Data.String.Interpolate
import qualified Data.Text as T
import Language.LSP.Test
import Render.Protocol
import qualified Render.Xdelta as Xdelta
import Test.Sandwich
import TestLib.Events
import TestLib.Main
import TestLib.Session


tests :: HasBaseContext context => SpecFree context IO ()
tests = describe "pages" $ do
  it "sends a file per page in page order, each diffed against the same page of the last render" $ do
    (docDir, script) <- setUpPagedDocument "a\nb\n"
    (first, second) <- withServer docDir ["--render", script] $ do
      doc <- start docDir 50 mempty
      (_, _, first) <- untilOutput
      changeDoc doc [whole "a\nB\n"]
      (_, _, second) <- untilOutput
      return (first, second)

    outputFilesDecoded first `shouldBe` [("main-1.txt", EncodingFull, "a\n"), ("main-2.txt", EncodingFull, "b\n")]
    outputBaseRenderId second `shouldBe` Just 1
    rebuilt <- liftIO $ mapM (\((_, _, patch), (_, _, base)) -> Xdelta.decode patch base) (zip (outputFilesDecoded second) (outputFilesDecoded first))
    [enc | (_, enc, _) <- outputFilesDecoded second] `shouldBe` [EncodingXdelta3, EncodingXdelta3]
    rebuilt `shouldBe` [Right "a\n", Right "B\n"]

  it "sends every page in full when the page count changes" $ do
    (docDir, script) <- setUpPagedDocument "a\nb\n"
    second <- withServer docDir ["--render", script] $ do
      doc <- start docDir 50 mempty
      _ <- untilOutput
      changeDoc doc [whole (T.unlines [T.pack (show n) | n <- [1 .. 10 :: Int]])]
      (_, _, second) <- untilOutput
      return second

    outputBaseRenderId second `shouldBe` Nothing
    outputFilesDecoded second `shouldBe` [(T.pack [i|main-#{n}.txt|], EncodingFull, BC.pack (show n <> "\n")) | n <- [1 .. 10 :: Int]]

  it "drops the pages of the previous render" $ do
    (docDir, script) <- setUpPagedDocument "a\nb\nc\n"
    second <- withServer docDir ["--render", script] $ do
      doc <- start docDir 50 mempty
      _ <- untilOutput
      changeDoc doc [whole "a\n"]
      (_, _, second) <- untilOutput
      return second

    [name | (name, _, _) <- outputFilesDecoded second] `shouldBe` ["main-1.txt"]

main :: IO ()
main = specMain tests
