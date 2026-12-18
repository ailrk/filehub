-- | The index of file names (NoodleOS.FileIndex): what a folder holds is
-- kept, searched by name, and gone when the folder no longer holds it.
module Test.FileIndex (spec) where

import NoodleOS.Prelude
import Data.ClientPath (AbsPath(..))
import Data.File (File(..), FileInfo, FileType(..), defaultFileInfo)
import NoodleOS.FileIndex (Entry(..))
import NoodleOS.FileIndex qualified as FileIndex
import NoodleOS.Env (Env(..))
import NoodleOS.Freshness qualified as Freshness
import NoodleOS.Monad (runNoodleOS)
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import Test.Hspec
import UnliftIO.Async (cancel)
import UnliftIO.Concurrent (threadDelay)
import Util.Env (defaultEnv, root, tid)


file, folder :: FilePath -> FileInfo
file p   = defaultFileInfo { path = AbsPath p, size = Just 3 }
folder p = defaultFileInfo { path = AbsPath p, content = Dir }


spec :: Spec
spec = describe "the index of file names" do
  let filled = do
        idx <- FileIndex.open ":memory:"
        FileIndex.replaceFolder idx tid (AbsPath "/r") [folder "/r/Docs", file "/r/Report 2026.pdf", file "/r/100%_done.txt"]
        FileIndex.replaceFolder idx tid (AbsPath "/r/Docs") [file "/r/Docs/report-old.PDF", file "/r/Docs/my report.md", folder "/r/Docs/Deep"]
        FileIndex.replaceFolder idx tid (AbsPath "/r/Docs/Deep") [file "/r/Docs/Deep/notes.md"]
        pure idx
      names idx ws = map (.name) <$> FileIndex.search idx [tid] ws 10

  it "finds names that have every word in them, whatever the case: those that start with the first word first, shorter ones before longer" do
    idx <- filled
    names idx ["report"]        `shouldReturn` ["report-old.PDF", "Report 2026.pdf", "my report.md"]
    names idx ["pdf", "old"]    `shouldReturn` ["report-old.PDF"]
    names idx ["nothing"]       `shouldReturn` []

  it "takes % and _ as themselves" do
    idx <- filled
    names idx ["%"]  `shouldReturn` ["100%_done.txt"]
    names idx ["_d"] `shouldReturn` ["100%_done.txt"]

  it "finds nothing in a target that wasn't asked about" do
    idx <- filled
    FileIndex.search idx [] ["report"] 10 >>= (`shouldBe` []) . map (.name)

  it "forgets what a folder no longer holds, and everything under it" do
    idx <- filled
    FileIndex.replaceFolder idx tid (AbsPath "/r") [file "/r/Report 2026.pdf"]
    names idx ["report"] `shouldReturn` ["Report 2026.pdf"]
    names idx ["notes"]  `shouldReturn` []
    names idx ["docs"]   `shouldReturn` []

  it "forgets a target that's gone" do
    idx <- filled
    FileIndex.keepOnly idx []
    names idx ["report"] `shouldReturn` []

  -- The target is followed (NoodleOS.Freshness): the folder is watched, so
  -- what's made in it from outside is known with nobody listing anything.
  it "learns of a file made behind noodleOS's back, and of its going" do
    let dir = root <> "followed/"
    removePathForcibly dir
    createDirectoryIfMissing True dir
    env <- defaultEnv
    _   <- runNoodleOS env Freshness.followTargets
    let found = map (.name) <$> FileIndex.search env.fileIndex [tid] ["made-outside"] 10
        -- Asked until it's so, for a few seconds: the watch hands on what it saw once a second.
        eventually want = go (40 :: Int) where
          go n = found >>= \got -> if got == want || n == 0 then got `shouldBe` want else threadDelay 250000 >> go (n - 1)
    threadDelay 1500000   -- the first walk, and the watch in place
    writeFile (dir <> "made-outside.txt") "x"
    eventually ["made-outside.txt"]
    removePathForcibly (dir <> "made-outside.txt")
    eventually []
    readTVarIO env.followers >>= traverse_ cancel
