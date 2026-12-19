{-# LANGUAGE LambdaCase #-}
-- | The index of file names (NoodleOS.FileIndex): what a folder holds is
-- kept, searched by name, and gone when the folder no longer holds it.
module Test.FileIndex (spec, locations, thumbnails) where

import NoodleOS.Prelude
import Data.ClientPath (AbsPath(..))
import Data.File (File(..), FileInfo, FileType(..), defaultFileInfo)
import NoodleOS.FileIndex (Entry(..))
import NoodleOS.FileIndex qualified as FileIndex
import NoodleOS.Location (Location)
import NoodleOS.Location qualified as Location
import Data.Maybe (fromJust)
import NoodleOS.Env (Env(..))
import NoodleOS.Freshness qualified as Freshness
import NoodleOS.Monad (runNoodleOS)
import NoodleOS.Target.Types qualified as Target
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removePathForcibly)
import Control.Concurrent.MVar (withMVar)
import System.Timeout (timeout)
import Codec.Picture (DynamicImage(..), Image(..), PixelRGB8(..), PixelRGBA8(..), PixelYCbCr8, decodeImage, dynamicMap, encodePng, generateImage)
import Codec.Picture.Jpg (encodeJpegAtQualityWithMetadata)
import Codec.Picture.Metadata qualified as Metadata
import Codec.Picture.Metadata.Exif (ExifData(..), ExifTag(..))
import Codec.Picture.Types (convertImage)
import NoodleOS.Thumbnail (Thumbnail(..))
import NoodleOS.Thumbnail qualified as Thumbnail
import Test.Hspec
import UnliftIO.Concurrent (forkIO, threadDelay)
import Util.Env (defaultEnv, root, target, tid)


-- | Paths are from the test target's root.
file, folder :: FilePath -> FileInfo
file p   = defaultFileInfo { path = AbsPath (root <> p), size = Just 3 }
folder p = defaultFileInfo { path = AbsPath (root <> p), content = Dir }

at :: FilePath -> Location
at p = fromJust (Location.inside target (AbsPath (root <> p)))


spec :: Spec
spec = describe "the index of file names" do
  let filled = do
        idx <- FileIndex.open ":memory:"
        _ <- FileIndex.replaceFolder idx (at "") [folder "Docs", file "Report 2026.pdf", file "100%_done.txt"]
        _ <- FileIndex.replaceFolder idx (at "Docs") [file "Docs/report-old.PDF", file "Docs/my report.md", folder "Docs/Deep"]
        _ <- FileIndex.replaceFolder idx (at "Docs/Deep") [file "Docs/Deep/notes.md"]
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
    FileIndex.replaceFolder idx (at "") [file "Report 2026.pdf"] `shouldReturn` True
    FileIndex.replaceFolder idx (at "") [file "Report 2026.pdf"] `shouldReturn` False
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


-- | NoodleOS.Location: a place in a target, which can't be outside it.
locations :: Spec
locations = describe "a location" do
  let among t = if t == tid then Just target else Nothing
  it "is its target and the path from the target's root, as text and back" do
    Location.toText (at "Docs/a b.txt") `shouldBe` (Target.toText tid <> "/Docs/a b.txt")
    Location.toText (at "")             `shouldBe` (Target.toText tid <> "/")
    Location.fromText among (Location.toText (at "Docs/a b.txt")) `shouldBe` Just (at "Docs/a b.txt")
    Location.fromText among (Target.toText tid <> "/")            `shouldBe` Just (at "")

  it "can't be outside its target, or in a target that isn't there" do
    Location.inside target (AbsPath "/etc/passwd")                           `shouldBe` Nothing
    Location.fromText among (Target.toText tid <> "/../../etc/passwd")       `shouldBe` Nothing
    Location.fromText (const Nothing) (Location.toText (at "Docs"))          `shouldBe` Nothing

  it "has the folder it's in, up to the target's top" do
    Location.parent (at "Docs/Deep") `shouldBe` Just (at "Docs")
    Location.parent (at "Docs")      `shouldBe` Just (at "")
    Location.parent (at "")          `shouldBe` Nothing


-- | NoodleOS.Thumbnail, and where thumbnails are kept (NoodleOS.FileIndex).
thumbnails :: Spec
thumbnails = describe "a thumbnail" do
  let photo w h = generateImage (\x y -> PixelRGB8 (fromIntegral (x `mod` 256)) (fromIntegral (y `mod` 256)) 120) w h
      jpeg about w h = lBS_toStrict (encodeJpegAtQualityWithMetadata 90 about (convertImage (photo w h) :: Image PixelYCbCr8))
      plain = jpeg mempty
      sizeOf t = either (const (0, 0)) (dynamicMap (\i -> (imageWidth i, imageHeight i))) (decodeImage t.bytes)


  it "reads an index kept in a file while it's being written, and sees what was written" do
    dir <- (<> "/noodleos-index-test") <$> getTemporaryDirectory
    removePathForcibly dir
    idx <- FileIndex.open (dir <> "/index")
    FileIndex.keepThumbnail idx (at "a.png") "v1" "image/jpeg" "small"
    FileIndex.thumbnailOf idx (at "a.png") "v1" `shouldReturn` Just ("image/jpeg", "small")
    -- Someone is writing (has the one connection that writes), for a second: reading doesn't wait.
    _ <- forkIO (withMVar idx.conn \_ -> threadDelay 1000000)
    threadDelay 50000
    timeout 300000 (FileIndex.thumbnailOf idx (at "a.png") "v1") `shouldReturn` Just (Just ("image/jpeg", "small"))
    removePathForcibly dir

  it "is the picture, no larger than a thumbnail on its longer side" do
    Just t <- pure (Thumbnail.make (plain 2000 1000))
    (t.mime, sizeOf t) `shouldBe` ("image/jpeg", (256, 128))
    -- Far smaller than what it's of.
    (bs_length t.bytes < bs_length (plain 2000 1000) `div` 10) `shouldBe` True

  it "leaves a small picture its size, and a see-through one see-through" do
    Just small <- pure (Thumbnail.make (plain 100 60))
    sizeOf small `shouldBe` (100, 60)
    let glass = lBS_toStrict (encodePng (generateImage (\x _ -> PixelRGBA8 255 0 0 (fromIntegral (x `mod` 256))) 600 300))
    Just t <- pure (Thumbnail.make glass)
    (t.mime, sizeOf t) `shouldBe` ("image/png", (256, 128))
    either (const False) (\case { ImageRGBA8 _ -> True; _ -> False }) (decodeImage t.bytes) `shouldBe` True

  it "is the way up the photo says it was taken" do
    let turned = Metadata.insert (Metadata.Exif TagOrientation) (ExifShort 6) mempty
    Just t <- pure (Thumbnail.make (jpeg turned 400 200))
    sizeOf t `shouldBe` (128, 256)

  it "isn't made of what isn't an image" do
    isNothing (Thumbnail.make "not a picture at all") `shouldBe` True
    Thumbnail.canMake "image/jpeg" `shouldBe` True
    Thumbnail.canMake "image/webp" `shouldBe` False

  it "is kept for the version of the file it was made of, and let go of when the file changes or goes" do
    idx <- FileIndex.open ":memory:"
    let photos fs = FileIndex.replaceFolder idx (at "") fs
        kept p    = fmap fst <$> FileIndex.thumbnailOf idx (at p) "v1"
    _ <- photos [file "a.jpg", file "b.jpg"]
    FileIndex.keepThumbnail idx (at "a.jpg") "v1" "image/jpeg" "aaa"
    FileIndex.keepThumbnail idx (at "b.jpg") "v1" "image/jpeg" "bbb"
    kept "a.jpg" `shouldReturn` Just "image/jpeg"
    FileIndex.thumbnailOf idx (at "a.jpg") "v2" `shouldReturn` Nothing
    -- Listed again, the same: both stay.
    _ <- photos [file "a.jpg", file "b.jpg"]
    kept "a.jpg" `shouldReturn` Just "image/jpeg"
    -- a.jpg is another file now (its size changed), b.jpg is gone.
    _ <- photos [(file "a.jpg") { size = Just 99 }]
    kept "a.jpg" `shouldReturn` Nothing
    kept "b.jpg" `shouldReturn` Nothing
