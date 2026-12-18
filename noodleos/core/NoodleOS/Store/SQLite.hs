{-# LANGUAGE RankNTypes #-}
-- | The store (NoodleOS.Store) in a SQLite file: a table per collection, one
-- for the history log. One connection, used one call at a time.
--
-- The file is made with auto_vacuum = FULL, so space freed by deleted rows
-- (expired sessions, revoked links) goes back to the disk without a VACUUM;
-- WAL lets reads go on while a write commits. The schema's version is
-- PRAGMA user_version; `migrations` takes an older file up to date.
module NoodleOS.Store.SQLite
  ( open
  ) where

import NoodleOS.Prelude
import Control.Concurrent.MVar (newMVar, withMVar)
import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.Time.Clock (getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Database.SQLite.Simple (Connection, Only(..), Query(..))
import Database.SQLite.Simple qualified as Sqlite
import NoodleOS.Store
import UnliftIO.Directory (createDirectoryIfMissing)
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)
import System.FilePath (takeDirectory)


-- | Open (or make) the store at a path; ":memory:" keeps it in memory, for a
-- run that remembers nothing.
open :: FilePath -> IO Store
open path = do
  when (path /= ":memory:") (createDirectoryIfMissing True (takeDirectory path))
  conn <- Sqlite.open path
  -- It holds sessions and share links: only noodleOS's user may read it (its
  -- -wal and -shm files are made with the same permissions).
  when (path /= ":memory:") $
    setFileMode path (ownerReadMode `unionFileModes` ownerWriteMode)
  -- Before any table: auto_vacuum can only be chosen for an empty file.
  Sqlite.execute_ conn "PRAGMA auto_vacuum = FULL"
  Sqlite.execute_ conn "PRAGMA journal_mode = WAL"
  Sqlite.execute_ conn "PRAGMA synchronous = NORMAL"
  Sqlite.execute_ conn "PRAGMA busy_timeout = 5000"
  migrate conn
  lock <- newMVar conn
  let use :: (Connection -> IO a) -> IO a
      use = withMVar lock
  pure Store
    { collection = \name -> collectionOf use (collectionTable name)
    , history = Log
        { append = \t v -> use \c -> Sqlite.execute c "INSERT INTO history (time, value) VALUES (?, ?)" (posix t, encode v)
        , recent = \n -> use \c -> do
            rows <- Sqlite.query c "SELECT value FROM (SELECT id, value FROM history ORDER BY id DESC LIMIT ?) ORDER BY id" (Only n)
            pure (mapMaybe (\(Only v) -> decode v) rows)
        , trim = \n -> use \c ->
            Sqlite.execute c "DELETE FROM history WHERE id <= (SELECT id FROM history ORDER BY id DESC LIMIT 1 OFFSET ?)" (Only n)
        }
    , replace = \groups -> use \c -> Sqlite.withTransaction c do
        now <- posix <$> getCurrentTime
        for_ groups \(name, docs) -> do
          let table = collectionTable name
          Sqlite.execute_ c (Query [i|DELETE FROM #{table}|])
          for_ docs \(k, v) -> Sqlite.execute c (Query [i|INSERT INTO #{table} (key, value, updated) VALUES (?, ?, ?)|]) (k, encode v, now)
    , close = use Sqlite.close
    }


collectionOf :: (forall a. (Connection -> IO a) -> IO a) -> Text -> Collection
collectionOf use table = Collection
  { get = \k -> use \c -> do
      rows <- Sqlite.query c (Query [i|SELECT value FROM #{table} WHERE key = ?|]) (Only k)
      pure case rows of
        (Only v : _) -> decode v
        []           -> Nothing
  , put = \k v -> use \c -> do
      now <- posix <$> getCurrentTime
      Sqlite.execute c (Query [i|INSERT INTO #{table} (key, value, updated) VALUES (?, ?, ?)
                                 ON CONFLICT (key) DO UPDATE SET value = excluded.value, updated = excluded.updated|]) (k, encode v, now)
  , delete = \k -> use \c -> Sqlite.execute c (Query [i|DELETE FROM #{table} WHERE key = ?|]) (Only k)
  , list = use \c -> do
      rows <- Sqlite.query_ c (Query [i|SELECT key, value FROM #{table} ORDER BY rowid|])
      pure [ (k, v) | (k, raw) <- rows, Just v <- [decode raw] ]
  }


-- | Each step takes the schema from its index to the next; user_version says
-- how many have run. Add steps at the end, never change one that shipped.
migrations :: [[Query]]
migrations =
  [ map table [Settings, Targets, JsPlugins, Sessions, SharedLinks, ActiveUsers, Workspaces]
    <> [ "CREATE TABLE toml_plugins (key TEXT PRIMARY KEY, value TEXT NOT NULL, updated INTEGER NOT NULL)"
       ,  "CREATE TABLE history (id INTEGER PRIMARY KEY AUTOINCREMENT, time INTEGER NOT NULL, value TEXT NOT NULL)" ]
  , [ "CREATE TABLE logins (key TEXT PRIMARY KEY, value TEXT NOT NULL, updated INTEGER NOT NULL)" ]
  , [ table Users ]
  , [ "CREATE TABLE desktops (key TEXT PRIMARY KEY, value TEXT NOT NULL, updated INTEGER NOT NULL)" ]
    -- Users were once in the config too (`logins` remembered their password
    -- hashes); now everyone is in `users`.
  , [ "DROP TABLE logins" ]
    -- Shared desktops became rooms.
  , [ "ALTER TABLE desktops RENAME TO rooms" ]
    -- Plugins are JavaScript only.
  , [ "DROP TABLE toml_plugins" ]
    -- A room is more than a name people share: it's kept, with what it grants.
  , [ "ALTER TABLE rooms RENAME TO room_members"
    , table Rooms
    , "INSERT INTO rooms (key, value, updated) SELECT DISTINCT json_extract(value, '$'), '{\"grants\":[]}', strftime('%s', 'now') FROM room_members"
    ]
  , [ table Avatars ]
    -- Being in a room became two things: who may go there (kept with the
    -- room), and where each one is now.
  , [ "UPDATE rooms SET value = json_set(value, '$.members', json((SELECT json_group_array(m.key) FROM room_members m WHERE json_extract(m.value, '$') = rooms.key)))"
    , "ALTER TABLE room_members RENAME TO room_occupants"
    ]
    -- The first admin is root (NoodleOS.Users.mayChange). Until now it
    -- wasn't kept who that was: taken to be the admin left unchanged longest.
  , [ "UPDATE users SET value = json_set(value, '$.root', json('true')) WHERE key = (SELECT key FROM users WHERE json_extract(value, '$.admin') ORDER BY updated, rowid LIMIT 1)" ]
  , [ table JsPluginVersions ]
  , [ table TargetCredentials ]
  ]
  where
    table name = Query [i|CREATE TABLE #{collectionTable name} (key TEXT PRIMARY KEY, value TEXT NOT NULL, updated INTEGER NOT NULL)|]


migrate :: Connection -> IO ()
migrate conn = do
  [Only version] <- Sqlite.query_ conn "PRAGMA user_version" :: IO [Only Int]
  when (version > length migrations) $
    throwIO (userError [i|the state file is from a newer noodleOS (schema #{version}; this one knows #{length migrations})|])
  for_ (zip [1 :: Int ..] (drop version migrations)) \(n, steps) -> Sqlite.withTransaction conn do
    traverse_ (Sqlite.execute_ conn) steps
    Sqlite.execute_ conn (Query [i|PRAGMA user_version = #{version + n}|])


encode :: Value -> Text
encode = txt_decode . lBS_toStrict . Aeson.encode

decode :: Text -> Maybe Value
decode = Aeson.decodeStrict . txt_encode

posix :: UTCTime -> Int
posix = truncate . utcTimeToPOSIXSeconds
