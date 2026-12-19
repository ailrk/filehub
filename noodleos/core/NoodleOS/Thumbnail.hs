{-# LANGUAGE ForeignFunctionInterface #-}
-- | A small picture of a picture: what the grid shows of an image, so a
-- folder of photos doesn't send every photo whole.
--
-- Made here, from the image's bytes, in C (cbits/thumbnail.c, with stb_image,
-- which is built into the binary): a photo takes a tenth of a second, not
-- seconds, and nothing is left for the collector to pick up. JPEG, PNG, GIF
-- and BMP are read; anything else (WebP, HEIC, SVG, a video) has no
-- thumbnail, and is shown as it was before there were any.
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
import Data.Bits (shiftL, (.|.))
import Foreign (Ptr, alloca, castPtr, nullPtr, peek)
import Foreign.C.Types (CInt(..), CUChar)
import System.IO.Unsafe (unsafePerformIO)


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
canMake mime = mime `elem` [ "image/jpeg", "image/png", "image/gif", "image/bmp", "image/x-ms-bmp" ]


-- | The thumbnail of an image, from its bytes: Nothing if they can't be
-- read as one. A photo that says which way up it was taken is turned that
-- way; one with see-through parts stays so (a PNG), any other is a JPEG.
make :: ByteString -> Maybe Thumbnail
make source = unsafePerformIO $                       -- what it gives depends on the bytes alone
  bs_unsafeUseAsCStringLen source \(from, size) ->
    alloca \length' -> alloca \png -> do
      made <- noodleos_thumbnail (castPtr from) (fromIntegral size) (fromIntegral side) (fromIntegral (orientation source)) 82 length' png
      if made == nullPtr then pure Nothing else do
        n     <- peek length'
        isPng <- peek png
        bytes <- bs_unsafePackMallocCStringLen (castPtr made, fromIntegral n)
        pure (Just Thumbnail { mime = if isPng /= 0 then "image/png" else "image/jpeg", bytes = bytes })

foreign import ccall safe "noodleos_thumbnail"
  noodleos_thumbnail :: Ptr CUChar -> CInt -> CInt -> CInt -> CInt -> Ptr CInt -> Ptr CInt -> IO (Ptr CUChar)


-- | Which way up a JPEG says it was taken (EXIF's orientation, 1 to 8): 1,
-- as it is, where it doesn't say.
orientation :: ByteString -> Int
orientation source
  | bs_take 2 source == "\xFF\xD8" = segments (bs_drop 2 source)
  | otherwise                      = 1
  where
    -- A JPEG's segments, up to the picture itself: FF, a marker, a length (which counts itself), that much.
    segments bytes = case bs_unpack (bs_take 4 bytes) of
      [0xFF, marker, hi, lo]
        | marker == 0xDA -> 1
        | marker == 0xE1, "Exif\0\0" `bs_isPrefixOf` inside -> tiff (bs_drop 6 inside)
        | otherwise      -> segments (bs_drop (2 + size) bytes)
        where size   = fromIntegral hi `shiftL` 8 .|. fromIntegral lo
              inside = bs_take (size - 2) (bs_drop 4 bytes)
      _ -> 1
    -- EXIF is a TIFF: its byte order, where its first list of entries is, then entries of twelve bytes.
    tiff exif = fromMaybe 1 do
      big <- case bs_unpack (bs_take 2 exif) of
        [0x4D, 0x4D] -> Just True
        [0x49, 0x49] -> Just False
        _            -> Nothing
      let number at count = case bs_unpack (bs_take count (bs_drop at exif)) of
            digits | length digits == count -> Just (foldl' (\n d -> n `shiftL` 8 .|. fromIntegral d) (0 :: Int) (if big then digits else reverse digits))
            _                               -> Nothing
      first   <- number 4 4
      entries <- number first 2
      listToMaybe [ way | entry <- [0 .. min entries 64 - 1], let at = first + 2 + entry * 12
                        , Just 0x0112 <- [number at 2], Just way <- [number (at + 8) 2], way >= 1, way <= 8 ]
