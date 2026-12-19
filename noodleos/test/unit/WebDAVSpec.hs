module WebDAVSpec (spec) where

import NoodleOS.Prelude
import Data.ClientPath (AbsPath(..))
import Data.File (File(..), FileType(..))
import NoodleOS.Storage.WebDAV (urlOf, pathOf, parseMultistatus, parseValidator)
import Test.Hspec
import Test.QuickCheck


base :: Text
base = "https://cloud.example.com/remote.php/dav/files/me"


spec :: Spec
spec = describe "NoodleOS.Storage.WebDAV" do
  it "puts a path under the target's URL, one encoded segment at a time" do
    urlOf base (AbsPath "/")               `shouldBe` base <> "/"
    urlOf base (AbsPath "/Photos/a b.jpg") `shouldBe` base <> "/Photos/a%20b.jpg"
    urlOf base (AbsPath "/100%/#1?")       `shouldBe` base <> "/100%25/%231%3F"

  it "reads an href back, as a full URL or as a server path, with or without a trailing slash" do
    pathOf base (base <> "/Photos/a%20b.jpg")                       `shouldBe` AbsPath "/Photos/a b.jpg"
    pathOf base "/remote.php/dav/files/me/Photos/"                  `shouldBe` AbsPath "/Photos"
    pathOf base "/remote.php/dav/files/me/"                         `shouldBe` AbsPath "/"
    pathOf "http://127.0.0.1:8099" "/Notes/todo.md"                 `shouldBe` AbsPath "/Notes/todo.md"

  it "any path survives the trip to a URL and back" do
    property $ \(Segments segs) ->
      let path = AbsPath (concatMap ("/" <>) segs)
       in pathOf base (urlOf base path) === (if null segs then AbsPath "/" else path)

  it "reads a multistatus: folders, files, sizes and times" do
    files <- either (fail . ("unreadable: " <>)) pure (parseMultistatus base multistatus)
    let byPath = [ (f.path, (f.content, f.size)) | f <- files ]
    byPath `shouldBe`
      [ (AbsPath "/Photos",       (Dir, Nothing))
      , (AbsPath "/Photos/a b.jpg", (Regular, Just 1234))
      ]
    fmap (.mtime) (listToMaybe (drop 1 files)) `shouldSatisfy` maybe False isJust

  it "takes a folder's ETag for a validator only from a server that has its own file ids (Nextcloud, ownCloud)" do
    let answer props missing = lBS_fromStrict . txt_encode $ txt_unlines
          [ "<?xml version=\"1.0\"?>"
          , "<d:multistatus xmlns:d=\"DAV:\" xmlns:oc=\"http://owncloud.org/ns\">"
          , " <d:response><d:href>/remote.php/dav/files/me/</d:href>"
          , "  <d:propstat><d:prop>" <> props <> "</d:prop><d:status>HTTP/1.1 200 OK</d:status></d:propstat>"
          , "  <d:propstat><d:prop>" <> missing <> "</d:prop><d:status>HTTP/1.1 404 Not Found</d:status></d:propstat>"
          , " </d:response></d:multistatus>"
          ]
    parseValidator (answer "<d:getetag>\"65f0a1\"</d:getetag><oc:fileid>42</oc:fileid>" "") `shouldBe` Just "\"65f0a1\""
    parseValidator (answer "<d:getetag>\"abc\"</d:getetag>" "<oc:fileid/>")                 `shouldBe` Nothing
    parseValidator (answer "" "<d:getetag/><oc:fileid/>")                                    `shouldBe` Nothing
    parseValidator "not xml"                                                                 `shouldBe` Nothing
  where
    multistatus = lBS_fromStrict . txt_encode $ txt_unlines
      [ "<?xml version=\"1.0\"?>"
      , "<d:multistatus xmlns:d=\"DAV:\">"
      , " <d:response><d:href>/remote.php/dav/files/me/Photos/</d:href>"
      , "  <d:propstat><d:prop><d:resourcetype><d:collection/></d:resourcetype>"
      , "   <d:getlastmodified>Tue, 15 Dec 2026 10:00:00 GMT</d:getlastmodified></d:prop>"
      , "   <d:status>HTTP/1.1 200 OK</d:status></d:propstat></d:response>"
      , " <d:response><d:href>/remote.php/dav/files/me/Photos/a%20b.jpg</d:href>"
      , "  <d:propstat><d:prop><d:resourcetype/><d:getcontentlength>1234</d:getcontentlength>"
      , "   <d:getlastmodified>Wed, 16 Dec 2026 08:30:00 GMT</d:getlastmodified></d:prop>"
      , "   <d:status>HTTP/1.1 200 OK</d:status></d:propstat></d:response>"
      , "</d:multistatus>"
      ]


-- | Folder and file names: anything but "/" and NUL, never "." or "..".
newtype Segments = Segments [String] deriving Show

instance Arbitrary Segments where
  arbitrary = Segments <$> listOf segment
    where
      segment = listOf1 (arbitraryPrintableChar `suchThat` (`notElem` ['/', '\0'])) `suchThat` (`notElem` [".", ".."])
