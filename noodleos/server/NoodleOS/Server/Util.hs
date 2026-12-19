{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
module NoodleOS.Server.Util
  ( withQueryParam
  , badRequest
  , throttle
  , contentDisposition
  , inLanguageOf
  , inDefaultLanguage
  )
  where

import NoodleOS.Prelude
import NoodleOS.Error (NoodleOSError (..))
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Text.Printf (printf)
import Prelude hiding (readFile)
import Servant.Server (err400, errBody)
import NoodleOS.Monad (NoodleOS)
import Control.Monad.Reader (ask)
import NoodleOS.Env (Env(..))
import NoodleOS.Session (SessionId, Session(..), withSession)
import NoodleOS.Template.Say (Saying, saying)


-- | Refuse a request for what's wrong with it, said in words the user is shown.
badRequest :: String -> NoodleOS a
badRequest why = throwIO (HTTPError err400 { errBody = lBS_fromStrict (txt_encode (txt_pack why)) })


-- | Ensure a query parameter presents, otherwise it's a client error
withQueryParam :: Maybe a -> NoodleOS a
withQueryParam m =
  case m of
    Just a  -> pure a
    Nothing -> throwIO do HTTPError err400


throttle :: (Monad m, Integral n) => n -> n -> m () -> m ()
throttle idx total action
  | total <= 0 = action
  | otherwise  =
      let
          steps = if
                     | total > 1000 -> total `div` 50
                     | total > 100  -> 20
                     | total > 10   -> 8
                     | otherwise    -> 3

          -- Ensure interval is at least 1 to avoid DivByZero
          interval = max 1 (total `div` steps)
      in
          when (idx `rem` interval == 0 || idx == total) action


-- | A Content-Disposition ("attachment" or "inline") for a file of this name: a quoted
-- ASCII fallback, plus the exact name percent-encoded as UTF-8 (RFC 6266).
contentDisposition :: String -> FilePath -> String
contentDisposition kind name =
  kind <> "; filename=\"" <> map asciiSafe name <> "\"; filename*=UTF-8''" <> concatMap pctEncode (bs_unpack (txt_encode (txt_pack name)))
  where
    asciiSafe c
      | c == '"' || c == '\\' || c < ' ' || c > '~' = '_'
      | otherwise                                    = c
    pctEncode w
      | isAttrChar w = [toEnum (fromIntegral w)]
      | otherwise    = printf "%%%02X" w
    -- RFC 5987 attr-char: letters, digits and !#$&+-.^_`|~
    isAttrChar w = let c = toEnum (fromIntegral w) :: Char
                    in w < 128 && (isAsciiUpper c || isAsciiLower c || isDigit c || c `elem` ("!#$&+-.^_`|~" :: String))


-- | Something drawn outside a page's template (a part of Settings, a
-- dialog), in the language of the session's person (NoodleOS.Template.Say).
inLanguageOf :: SessionId -> (Saying => a) -> NoodleOS a
inLanguageOf sessionId drawn = do
  locale <- withSession sessionId (pure . (.locale))
  pure (saying locale drawn)


-- | Something drawn for whoever has no session to say their language (a
-- share link's visitor): in the language sessions start in.
inDefaultLanguage :: (Saying => a) -> NoodleOS a
inDefaultLanguage drawn = do
  env    <- ask
  locale <- readTVarIO env.locale
  pure (saying locale drawn)
