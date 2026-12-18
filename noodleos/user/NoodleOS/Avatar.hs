{-# LANGUAGE NamedFieldPuns #-}
-- | Avatars: a small picture a user uploads of themselves, shown wherever
-- they are (their profile, the Users tool, the circles of who's here). Kept in
-- the state file. The browser sends it already cut square and small, as a JPEG.
module NoodleOS.Avatar
  ( Avatar(..)
  , load
  , set
  , remove
  , urlOf
  ) where

import NoodleOS.Prelude
import Data.Aeson (Value, object, (.=), (.:), withObject)
import Data.Aeson.Types (parseMaybe)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as Base64
import Data.Time.Clock.POSIX (getPOSIXTime)
import NoodleOS.Auth.Types (AuthId, authIdFromKey, authIdKey)
import NoodleOS.Avatar.Types (Avatar(..))
import NoodleOS.Store (Collection(..), Store(..), CollectionName(Avatars))
import NoodleOS.Users.State (MonadUsers(..), UserState(..))


load :: Collection -> IO (Map AuthId Avatar)
load c = do
  rows <- c.list
  pure (map_fromList [ (aid, a) | (k, v) <- rows, Just aid <- [authIdFromKey k], Just a <- [decode v] ])
  where
    decode :: Value -> Maybe Avatar
    decode v = do
      (version, encoded) <- parseMaybe (withObject "avatar" \o -> (,) <$> o .: "version" <*> o .: "jpeg") v
      jpeg <- either (const Nothing) Just (Base64.decode (txt_encode encoded))
      pure Avatar { version, jpeg }


-- | A user's new picture, or why it isn't taken.
set :: MonadUsers m => AuthId -> ByteString -> m (Either Text ())
set aid jpeg
  | BS.length jpeg > mostBytes                 = pure (Left "That picture is too large")
  | not (jpegMagic `BS.isPrefixOf` jpeg)       = pure (Left "That isn't a JPEG picture")
  | otherwise = do
      state   <- userState
      version <- liftIO (round <$> getPOSIXTime)
      atomically (modifyTVar' state.avatars (map_insert aid Avatar { version, jpeg }))
      liftIO ((state.store.collection Avatars).put (authIdKey aid)
        (object [ "version" .= version, "jpeg" .= txt_decode (Base64.encode jpeg) ]))
      pure (Right ())
  where
    mostBytes = 200 * 1024
    jpegMagic = BS.pack [0xFF, 0xD8, 0xFF]


remove :: MonadUsers m => AuthId -> m ()
remove aid = do
  state <- userState
  atomically (modifyTVar' state.avatars (map_delete aid))
  liftIO ((state.store.collection Avatars).delete (authIdKey aid))


-- | Where a user's picture is served, if they have one.
urlOf :: Map AuthId Avatar -> AuthId -> Maybe Text
urlOf avatars aid = map_lookup aid avatars <&> \a -> "/avatar/" <> authIdKey aid <> "?v=" <> txt_pack (show a.version)
