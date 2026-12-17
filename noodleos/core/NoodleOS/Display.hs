{-# LANGUAGE MultiWayIf #-}
module NoodleOS.Display
  ( Resolution(..)
  , Display(..)
  , DeviceType(..)
  , classify
  , detectDeviceType
  , toReadableSize
  ) where

import NoodleOS.Prelude
import Servant (ToHttpApiData(..), FromHttpApiData(..))
import Web.FormUrlEncoded (FromForm(..), parseUnique)
import Text.Printf (printf)
import Text.Read (readMaybe)


data Resolution = Resolution
  { width  :: Int
  , height :: Int
  }
  deriving (Show, Eq, Ord)


instance ToHttpApiData Resolution where
  toUrlPiece (Resolution w h) = toUrlPiece (show w ++ "x" ++ show h)


-- | e.g 1920x1080
instance FromHttpApiData Resolution where
  parseUrlPiece res =
    case txt_splitOn "x" res of
      x:y:_ -> do
        maybe (Left "invalid resolution") (\(w, h) -> pure $ Resolution w h) do
          w <- readMaybe (txt_unpack x)
          h <- readMaybe (txt_unpack y)
          pure (w, h)
      _ -> Left "unknown resolution"


instance FromForm Resolution where
  fromForm f = do
    res <- parseUnique "res" f
    parseUrlPiece res


data Display
  = Mobile
  | Desktop
  | NoDisplay
  deriving (Show, Eq, Ord)


instance ToHttpApiData Display where
  toUrlPiece = toUrlPiece . show


instance FromHttpApiData Display where
  parseUrlPiece "Mobile"    = pure Mobile
  parseUrlPiece "Desktop"   = pure Desktop
  parseUrlPiece "NoDisplay" = pure NoDisplay
  parseUrlPiece _           = Left "unknown display"



classify :: Resolution -> Display
classify (Resolution w h)
  | isMobile  = Mobile
  | otherwise = Desktop
  where
    aspect   = fromIntegral w / fromIntegral h :: Double
    isMobile = w < 768 || aspect < 0.75


data DeviceType
  = DeviceMobile
  | DeviceTablet
  | DeviceBot
  | DeviceDesktop
  | DeviceUnknown
  deriving (Show, Eq)


detectDeviceType :: ByteString -> DeviceType
detectDeviceType ua
  | hasAny ["bot", "crawl", "spider", "slurp", "facebookexternalhit"]         = DeviceBot
  | hasAny ["mobile", "iphone", "android"] && not (hasAny ["ipad", "tablet"]) = DeviceMobile
  | hasAny ["ipad", "tablet"]                                                 = DeviceTablet
  | hasAny ["windows", "macintosh", "x11", "linux"]                           = DeviceDesktop
  | otherwise                                                                 = DeviceUnknown
  where
    t = txt_toLower (txt_decode ua)
    hasAny keywords = any (`txt_isInfixOf` t) keywords


toReadableSize :: Integer -> String
toReadableSize nbytes =
  if | nB  == 0  -> "0 B"
     | nTb >= 1  -> printf "%.1f TB" (nTb :: Double)
     | nGb >= 1  -> printf "%.1f GB" (nGb :: Double)
     | nMb >= 1  -> printf "%.1f MB" (nMb :: Double)
     | nKb >= 1  -> printf "%.1f KB" (nKb :: Double)
     | nB  >= 1  -> printf "%.0f B" (nB :: Double)
     | otherwise -> "unknown"
  where
    nB  = fromIntegral nbytes
    nKb = fromIntegral nbytes / (2 ^ (10 :: Integer))
    nMb = fromIntegral nbytes / (2 ^ (20 :: Integer))
    nGb = fromIntegral nbytes / (2 ^ (30 :: Integer))
    nTb = fromIntegral nbytes / (2 ^ (40 :: Integer))
