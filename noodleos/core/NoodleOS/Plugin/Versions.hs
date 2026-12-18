{-# LANGUAGE NamedFieldPuns #-}
-- | The versions of the JavaScript plugins added in Settings. Every code a
-- plugin has had is kept, each known by the hash of its content, so an
-- earlier one can be brought back.
--
-- They're in the state file, apart from the plugins themselves (which are
-- only their current code: NoodleOS.Plugin), one document a plugin, read
-- when Settings asks.
module NoodleOS.Plugin.Versions
  ( Version(..)
  , hashOf
  , versionsOf
  , rename
  , forget
  ) where

import NoodleOS.Prelude
import Control.Monad.Reader (ask)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Aeson (FromJSON(..), ToJSON(..), object, withObject, (.:), (.=))
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Plugin (JsPluginSource(..), addedJsKey)
import NoodleOS.Store (Collection(..), Store(..), CollectionName(JsPluginVersions), getDoc, putDoc)
import NoodleOS.Types (Env(..))
import Text.Printf (printf)


data Version = Version
  { hash   :: Text      -- ^ of the code: what the version is known by
  , at     :: UTCTime   -- ^ when it was last made the plugin's code
  , source :: Text
  }

instance ToJSON Version where
  toJSON v = object [ "hash" .= v.hash, "at" .= v.at, "source" .= v.source ]

instance FromJSON Version where
  parseJSON = withObject "version" \o -> Version <$> o .: "hash" <*> o .: "at" <*> o .: "source"


-- | A code's hash: SHA-256, in hex.
hashOf :: Text -> Text
hashOf = txt_pack . bs_foldr (\byte rest -> printf "%02x" byte <> rest) "" . SHA256.hash . txt_encode


-- | No more than this are kept of one plugin: the oldest go.
mostKept :: Int
mostKept = 30


-- | A plugin's versions, newest first; the first is its code now. Code not
-- seen before (just saved, or from before versions were kept) becomes the
-- newest; code it had before comes back to the front.
versionsOf :: JsPluginSource -> NoodleOS [Version]
versionsOf p = do
  c    <- collection
  kept <- liftIO (fromMaybe [] <$> getDoc (\_ -> pure ()) c (addedJsKey p.name))
  let hash = hashOf p.source
  case kept of
    v : _ | v.hash == hash -> pure kept
    _ -> do
      now <- liftIO time_now
      let versions = take mostKept (Version { hash, at = now, source = p.source } : filter ((/= hash) . (.hash)) kept)
      liftIO (putDoc c (addedJsKey p.name) versions)
      pure versions


-- | The plugin has another name: its versions go with it.
rename :: Text -> Text -> NoodleOS ()
rename old new = unless (addedJsKey old == addedJsKey new) do
  c <- collection
  liftIO $ c.get (addedJsKey old) >>= traverse_ \versions -> do
    c.put (addedJsKey new) versions
    c.delete (addedJsKey old)


-- | The plugin is gone, and its versions with it.
forget :: Text -> NoodleOS ()
forget name = collection >>= \c -> liftIO (c.delete (addedJsKey name))


collection :: NoodleOS Collection
collection = (\env -> env.store.collection JsPluginVersions) <$> ask
