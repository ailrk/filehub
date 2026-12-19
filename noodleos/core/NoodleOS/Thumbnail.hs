{-# LANGUAGE LambdaCase #-}
-- | A small picture of a picture: what the grid shows of an image, so a
-- folder of photos doesn't send every photo whole.
--
-- Made here, from the image's bytes, with no program or library outside the
-- binary: JPEG, PNG, GIF, BMP and TIFF are read; anything else (WebP, HEIC,
-- SVG, a video) has no thumbnail, and is shown as it was before there were any.
--
-- Kept, once made, beside the index of names (NoodleOS.FileIndex), which is
-- also what lets go of one when its file changes or goes.
module NoodleOS.Thumbnail
  ( Thumbnail(..)
  , canMake
  , make
  , side
  , sourceAtMost
  ) where

import NoodleOS.Prelude
import Codec.Picture (DynamicImage(..), Image(..), PixelRGB8(..), PixelRGBA8(..), convertRGBA8, decodeImageWithMetadata, encodePng, generateImage, pixelAt)
import Codec.Picture.Jpg (encodeJpegAtQuality)
import Codec.Picture.Metadata qualified as Metadata
import Codec.Picture.Metadata.Exif (ExifData(..), ExifTag(..))
import Codec.Picture.Types (convertImage, dropAlphaLayer)
import Data.Vector.Storable qualified as Storable


data Thumbnail = Thumbnail
  { mime  :: Text
  , bytes :: ByteString
  }


-- | The longer side of a thumbnail, in pixels: twice what the grid shows it
-- at, for screens that have the dots.
side :: Int
side = 256

-- | An image larger than this (in bytes) isn't read to make one from: it's
-- held whole in memory while it is.
sourceAtMost :: Integer
sourceAtMost = 48 * 1024 * 1024


-- | Can a thumbnail be made of a file of this type?
canMake :: ByteString -> Bool
canMake mime = mime `elem` [ "image/jpeg", "image/png", "image/gif", "image/bmp", "image/tiff", "image/x-ms-bmp" ]


-- | The thumbnail of an image, from its bytes: Nothing if they can't be
-- read as one. A photo that says which way up it was taken is turned that
-- way; one with see-through parts stays so (a PNG), any other is a JPEG.
make :: ByteString -> Maybe Thumbnail
make source = case decodeImageWithMetadata source of
  Left _ -> Nothing
  Right (picture, about) ->
    let small = upright (orientation about) (shrink side (convertRGBA8 picture))
    in Just if seeThrough picture
         then Thumbnail { mime = "image/png",  bytes = lBS_toStrict (encodePng small) }
         else Thumbnail { mime = "image/jpeg", bytes = lBS_toStrict (encodeJpegAtQuality 82 (convertImage (dropAlphaLayer small :: Image PixelRGB8))) }
  where
    orientation about = case Metadata.lookup (Metadata.Exif TagOrientation) about of
      Just (ExifShort n) -> fromIntegral n
      _                  -> 1 :: Int
    seeThrough = \case
      ImageRGBA8 _  -> True
      ImageRGBA16 _ -> True
      ImageYA8 _    -> True
      ImageYA16 _   -> True
      _             -> False


-- | The image no larger than `most` on its longer side: each pixel of the
-- result is the average of the pixels it stands for, which is what keeps a
-- photo made much smaller from looking gritty.
shrink :: Int -> Image PixelRGBA8 -> Image PixelRGBA8
shrink most image@(Image w h pixels)
  | w <= most && h <= most = image
  | otherwise              = generateImage pixel w' h'
  where
    w' = max 1 (w * most `div` max w h)
    h' = max 1 (h * most `div` max w h)
    pixel x y =
      let x0 = x * w `div` w'
          x1 = max (x0 + 1) ((x + 1) * w `div` w')
          y0 = y * h `div` h'
          y1 = max (y0 + 1) ((y + 1) * h `div` h')
          count = (x1 - x0) * (y1 - y0)
          -- One channel, summed over the block.
          total channel =
            let row yy acc | yy >= y1  = acc
                           | otherwise = row (yy + 1) (column yy x0 acc)
                column yy xx acc | xx >= x1  = acc
                                 | otherwise = column yy (xx + 1) (acc + fromIntegral (Storable.unsafeIndex pixels ((yy * w + xx) * 4 + channel)))
            in row y0 (0 :: Int)
          mean channel = fromIntegral (total channel `div` count)
      in PixelRGBA8 (mean 0) (mean 1) (mean 2) (mean 3)


-- | The image the way up its EXIF orientation says (1: as it is).
upright :: Int -> Image PixelRGBA8 -> Image PixelRGBA8
upright how image@(Image w h _) = case how of
  2 -> generateImage (\x y -> at (w - 1 - x) y) w h              -- mirrored
  3 -> generateImage (\x y -> at (w - 1 - x) (h - 1 - y)) w h    -- upside down
  4 -> generateImage (\x y -> at x (h - 1 - y)) w h              -- flipped
  5 -> generateImage (\x y -> at y x) h w                        -- mirrored, on its side
  6 -> generateImage (\x y -> at y (h - 1 - x)) h w              -- on its side (turn right)
  7 -> generateImage (\x y -> at (w - 1 - y) (h - 1 - x)) h w    -- mirrored, on its other side
  8 -> generateImage (\x y -> at (w - 1 - y) x) h w              -- on its other side (turn left)
  _ -> image
  where at = pixelAt image
