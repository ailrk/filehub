{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
-- | What backend plugin messages carry, in noodleOS's own types: files
-- (Data.File) and [[target]] tables (Text.Toml). The protocol itself is in
-- NoodleOS.Sidecar.Protocol (the `noodleos-sidecar` library).
module NoodleOS.Sidecar.Shapes
  ( fileInfoFromJSON
  , fileInfoToJSON
  , tomlToJSON
  ) where

import NoodleOS.Prelude
import Data.Aeson ((.=), (.:), (.:?), Value(..), object)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseEither, withObject)
import Data.Bifunctor (first)
import Data.ClientPath (AbsPath(..))
import Data.File (File(..), FileInfo, FileType(..), IsLink(..))
import Data.Map.Strict qualified as Map
import Data.Vector qualified as Vector
import Text.Toml (TomlTable, TomlValue(..))


-- | A file as plugins describe it:
-- { path, type: "file"|"dir", size?, mtime?, atime?, mime?, link?: "none"|"link"|"broken" }
fileInfoFromJSON :: Value -> Either Text FileInfo
fileInfoFromJSON = first txt_pack . parseEither parser
  where
    parser :: Value -> Parser FileInfo
    parser = withObject "FileInfo" \o -> do
      path  <- o .: "path"
      ty    <- o .: "type"
      size  <- o .:? "size"
      mtime <- o .:? "mtime" :: Parser (Maybe UTCTime)
      atime <- o .:? "atime"
      mime  <- o .:? "mime"
      link  <- o .:? "link"
      content <- case ty :: Text of
        "file" -> pure Regular
        "dir"  -> pure Dir
        other  -> fail ("unknown file type: " <> txt_unpack other)
      isLink <- case fromMaybe "none" link :: Text of
        "none"   -> pure NotLink
        "link"   -> pure Link
        "broken" -> pure BrokenLink
        other    -> fail ("unknown link: " <> txt_unpack other)
      when (maybe False (< 0) size) (fail "negative size")
      pure File
        { path     = AbsPath (txt_unpack path)
        , atime, mtime, size
        , mimetype = maybe (if content == Dir then "inode/directory" else "application/octet-stream") txt_encode mime
        , isLink, content
        }


fileInfoToJSON :: FileInfo -> Value
fileInfoToJSON f = object $
  [ "path" .= f.path.unAbsPath
  , "type" .= (case f.content of Dir -> "dir"; Regular -> "file" :: Text)
  , "mime" .= txt_decode f.mimetype
  , "link" .= (case f.isLink of NotLink -> "none"; Link -> "link"; BrokenLink -> "broken" :: Text)
  ]
  <> [ "size" .= s | Just s <- [f.size] ]
  <> [ "mtime" .= t | Just t <- [f.mtime] ]
  <> [ "atime" .= t | Just t <- [f.atime] ]


-- | A [[target]] table, as JSON for the plugin.
tomlToJSON :: TomlTable -> Value
tomlToJSON = Object . fromMapText . Map.map go
  where
    go = \case
      TString s         -> String s
      TInt n            -> Number (fromIntegral n)
      TBool b           -> Bool b
      TArray vs         -> Array (Vector.fromList (map go vs))
      TTable t          -> tomlToJSON t
      TArrayOfTables ts -> Array (Vector.fromList (map tomlToJSON ts))
    fromMapText = KeyMap.fromMapText
