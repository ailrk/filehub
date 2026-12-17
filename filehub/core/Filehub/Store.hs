{-# LANGUAGE TupleSections #-}
{-# LANGUAGE LambdaCase #-}
-- | Where Filehub keeps what it learns and what users change while it runs:
-- settings made in the UI, sessions, share links, active users, the history
-- of operations, workspace state. (What the operator declares is the config
-- file's, and never written.)
--
-- A store is a few collections of JSON documents by key, a log, and an atomic
-- replace. Each part of Filehub encodes its own documents, so the store knows
-- nothing of sessions or links, and another engine needs only implement this
-- record. Filehub.Store.SQLite is the one there is.
module Filehub.Store
  ( Store(..)
  , Collection(..)
  , Log(..)
  , CollectionName(..)
  , collectionTable
  , getDoc
  , putDoc
  , allDocs
  ) where

import Filehub.Prelude
import Data.Aeson (FromJSON, ToJSON, Value)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (parseEither)


data CollectionName
  = Settings       -- ^ theme, locale: key → value
  | Targets        -- ^ targets added in Settings: id → { type, toml }
  | TomlPlugins    -- ^ TOML plugins added in Settings: name → { position, toml }
  | JsPlugins      -- ^ JS plugins added in Settings: name → { position, source }
  | Sessions       -- ^ a hash of the session id → the session's lasting state
  | SharedLinks    -- ^ link hash → link
  | ActiveUsers    -- ^ auth id → who, since when
  | Workspaces     -- ^ auth id → { version, state }
  | Logins         -- ^ username → a hash of its password, as the config last had it
  | Users          -- ^ auth id → a user made by an admin: name, password hash or email, grants
  | Desktops       -- ^ auth id → the shared desktop that user is on (its name)
  deriving (Show, Eq, Ord, Enum, Bounded)


collectionTable :: CollectionName -> Text
collectionTable = \case
  Settings    -> "settings"
  Targets     -> "targets"
  TomlPlugins -> "toml_plugins"
  JsPlugins   -> "js_plugins"
  Sessions    -> "sessions"
  SharedLinks -> "shared_links"
  ActiveUsers -> "active_users"
  Workspaces  -> "workspaces"
  Logins      -> "logins"
  Users       -> "users"
  Desktops    -> "desktops"


-- | Documents by key.
data Collection = Collection
  { get    :: Text -> IO (Maybe Value)
  , put    :: Text -> Value -> IO ()
  , delete :: Text -> IO ()
  , list   :: IO [(Text, Value)]
  }


-- | Entries in the order they were added: the history of operations.
data Log = Log
  { append :: UTCTime -> Value -> IO ()
  , recent :: Int -> IO [Value]       -- ^ the latest n, oldest first
  , trim   :: Int -> IO ()            -- ^ keep only the latest n
  }


data Store = Store
  { collection :: CollectionName -> Collection
  , history    :: Log
    -- | Replace these collections' contents at once: all or nothing.
  , replace    :: [(CollectionName, [(Text, Value)])] -> IO ()
  , close      :: IO ()
  }


-- | A document, decoded; one that won't decode is reported, and treated as missing.
getDoc :: FromJSON a => (Text -> IO ()) -> Collection -> Text -> IO (Maybe a)
getDoc warn c k = c.get k >>= \case
  Nothing -> pure Nothing
  Just v  -> decodeOr warn k v


putDoc :: ToJSON a => Collection -> Text -> a -> IO ()
putDoc c k = c.put k . Aeson.toJSON


-- | Every document that decodes; the others are reported and skipped.
allDocs :: FromJSON a => (Text -> IO ()) -> Collection -> IO [(Text, a)]
allDocs warn c = do
  docs <- c.list
  catMaybes <$> for docs \(k, v) -> fmap (k,) <$> decodeOr warn k v


decodeOr :: FromJSON a => (Text -> IO ()) -> Text -> Value -> IO (Maybe a)
decodeOr warn k v = case parseEither Aeson.parseJSON v of
  Right a -> pure (Just a)
  Left e  -> warn [i|stored document #{k} doesn't decode, skipped: #{e}|] >> pure Nothing
