-- | Drive as a tree of paths. Drive knows files by id, a folder may hold two
-- files of one name, and Google Docs have no bytes of their own; noodleOS knows
-- files by path. So a folder's listing names its entries the way a file system
-- would:
--
-- * a Google Doc, Sheet, Slides or Drawing is shown with the extension it's
--   exported as (Report → Report.docx); Forms, Sites and the like, which can't
--   be exported, aren't shown;
-- * a shortcut is a link, to a file or a folder;
-- * "/" in a name becomes "∕";
-- * of files with one name, the oldest keeps it, and the others get a part of
--   their id: photo.jpg, photo (~1a2B3c4D).jpg.
--
-- A path is found by walking these listings, which are kept a little while
-- and dropped when noodleOS changes the folder.
module NoodleOS.GDrive.Files
  ( Object(..)
  , Kind(..)
  , Export(..)
  , Entry(..)
  , objectFields
  , folderMime
  , shortcutMime
  , kindOf
  , exportFor
  , entries
  , entryOf
  , named
  , driveName
  , validId
  , splitPath
  , validName
  ) where

import Prelude hiding (id)
import Data.Aeson (FromJSON(..), (.:), (.:?), withObject)
import Data.Char (isAlphaNum)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime)
import NoodleOS.Sidecar.Plugin (failWith)
import Text.Read (readMaybe)


-- | A Drive file, as files.get and files.list give it.
data Object = Object
  { id       :: Text
  , name     :: Text
  , mimeType :: Text
  , size     :: Maybe Integer
  , modified :: Maybe UTCTime
  , viewed   :: Maybe UTCTime
  , created  :: Maybe UTCTime
  , shortcut :: Maybe (Text, Text)   -- ^ a shortcut's target: its id and mime type
  } deriving (Show, Eq)

instance FromJSON Object where
  parseJSON = withObject "file" \o -> do
    id       <- o .: "id"
    name     <- o .: "name"
    mimeType <- o .: "mimeType"
    size     <- (>>= readMaybe) <$> o .:? "size"     -- a string, in Drive's JSON
    modified <- o .:? "modifiedTime"
    viewed   <- o .:? "viewedByMeTime"
    created  <- o .:? "createdTime"
    shortcut <- o .:? "shortcutDetails" >>= traverse (withObject "shortcutDetails" \s -> (,) <$> s .: "targetId" <*> s .: "targetMimeType")
    pure Object { id, name, mimeType, size, modified, viewed, created, shortcut }


objectFields :: Text
objectFields = "id,name,mimeType,size,modifiedTime,viewedByMeTime,createdTime,shortcutDetails(targetId,targetMimeType)"


folderMime, shortcutMime :: Text
folderMime   = "application/vnd.google-apps.folder"
shortcutMime = "application/vnd.google-apps.shortcut"


-- | What a Google file is exported as.
data Export = Export { mime :: Text, extension :: Text } deriving (Show, Eq)

data Kind = Folder | Blob | Native Export | Hidden deriving (Show, Eq)


kindOf :: Text -> Kind
kindOf mime
  | mime == folderMime                          = Folder
  | Just e <- exportFor mime                    = Native e
  | "application/vnd.google-apps." `T.isPrefixOf` mime = Hidden   -- forms, sites, maps: no file to give
  | otherwise                                   = Blob


exportFor :: Text -> Maybe Export
exportFor = \case
  "application/vnd.google-apps.document"     -> Just (Export "application/vnd.openxmlformats-officedocument.wordprocessingml.document" ".docx")
  "application/vnd.google-apps.spreadsheet"  -> Just (Export "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet" ".xlsx")
  "application/vnd.google-apps.presentation" -> Just (Export "application/vnd.openxmlformats-officedocument.presentationml.presentation" ".pptx")
  "application/vnd.google-apps.drawing"      -> Just (Export "image/png" ".png")
  "application/vnd.google-apps.script"       -> Just (Export "application/vnd.google-apps.script+json" ".json")
  "application/vnd.google-apps.jam"          -> Just (Export "application/pdf" ".pdf")
  _ -> Nothing


-- | A file as a listing shows it.
data Entry = Entry
  { name    :: Text          -- ^ its name in the listing
  , object  :: Object        -- ^ itself: renamed, moved, deleted
  , content :: Text          -- ^ the id its contents are read from: a shortcut's target
  , kind    :: Kind          -- ^ of the contents
  , link    :: Bool          -- ^ a shortcut
  } deriving (Show, Eq)


-- | The entry under another name.
named :: Text -> Entry -> Entry
named n Entry { object, content, kind, link } = Entry { name = n, object, content, kind, link }


-- | An entry, named as it would be on its own (no other file of its name).
entryOf :: Object -> Maybe Entry
entryOf o = case kindOf effectiveMime of
  Hidden -> Nothing
  k      -> Just Entry { name = sanitize (withExtension k o.name), object = o, content, kind = k, link = isLink }
  where
    isLink = o.mimeType == shortcutMime
    (content, effectiveMime) = case o.shortcut of
      Just (target, mime) | isLink -> (target, mime)
      _                            -> (o.id, o.mimeType)


-- | A folder's entries, each with a name of its own.
entries :: [Object] -> [Entry]
entries objs = concatMap rename (Map.elems groups)
  where
    groups = Map.fromListWith (flip (<>)) [ (e.name, [e]) | e <- mapMaybe entryOf objs ]
    rename es = case sortOn (\e -> (e.object.created, e.object.id)) es of
      (first : rest) -> first : [ named (disambiguate e) e | e <- rest ]
      []             -> []
    disambiguate e =
      let (stem, ext) = splitExtension e.name
      in stem <> " (~" <> T.take 8 e.object.id <> ")" <> ext


withExtension :: Kind -> Text -> Text
withExtension (Native e) n | not (T.toLower e.extension `T.isSuffixOf` T.toLower n) = n <> e.extension
withExtension _ n = n


sanitize :: Text -> Text
sanitize n0 =
  let n = T.replace "/" "∕" (T.filter (/= '\0') n0)
  in if n `elem` ["", ".", ".."] then n <> "_" else n


-- | The name to give Drive for a file shown as `new`, which was shown as
-- `old`: a Google Doc keeps its export extension out of its name.
driveName :: Entry -> Text -> Text
driveName e new = case e.kind of
  Native ex | not e.link, Just stem <- T.stripSuffix ex.extension new, not (T.null stem) -> stem
  _ -> new


-- | "photo.tar.gz" → ("photo.tar", ".gz"); a leading dot isn't an extension.
splitExtension :: Text -> (Text, Text)
splitExtension n = case T.breakOnEnd "." n of
  (pre, ext) | T.length pre > 1, not (T.null ext), T.length ext <= 10, not (T.any (== ' ') ext) -> (T.dropEnd 1 pre, "." <> ext)
  _ -> (n, "")


-- | Drive ids: letters, digits, - and _. Anything else goes nowhere near a query.
validId :: Text -> Bool
validId t = not (T.null t) && T.length t < 200 && T.all (\c -> isAlphaNum c && c < '\x80' || c == '-' || c == '_') t


-- | A target path, "/a/b", as names; ".." is refused.
splitPath :: Text -> IO [Text]
splitPath p = do
  let parts = filter (\s -> not (T.null s) && s /= ".") (T.splitOn "/" p)
  if ".." `elem` parts then failWith "invalid_path" "a path may not climb with .." else pure parts


validName :: Text -> IO ()
validName n
  | T.null n || n `elem` [".", ".."] || T.any (\c -> c == '/' || c == '\0') n = failWith "invalid_path" ("not a file name: " <> n)
  | otherwise = pure ()
