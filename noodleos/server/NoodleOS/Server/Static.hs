{-# LANGUAGE TemplateHaskell #-}

module NoodleOS.Server.Static where

import NoodleOS.Prelude
import Control.Monad.Reader (asks)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Aeson (object, KeyValue (..), Value)
import Data.ByteString.Base64 qualified as Base64
import Data.List qualified as L
import NoodleOS.Env (Env(..))
import NoodleOS.Error ( NoodleOSError(..) )
import NoodleOS.Monad
import NoodleOS.Server.Static.QQ (staticFiles)
import NoodleOS.Theme qualified as Theme
import NoodleOS.Types (Theme(..))
import Network.Mime qualified as Mime
import Prelude hiding (init, readFile)
import Servant (Header , Headers  , addHeader    , err404     , errBody)


-- | Both themes in one stylesheet, each under its name: the page's root says
-- which is shown (data-theme, set by `themeBoot` and js/theme.ts). The
-- config's own themes stand in for the built-in ones.
themeCss :: NoodleOS ByteString
themeCss = do
  customDark  <- asks (.customThemeDark)
  customLight <- asks (.customThemeLight)
  let builtIn name = map_findWithDefault "" name staticFiles
  pure $ bs_intercalate "\n"
    [ builtIn "theme.css"
    , maybe (builtIn "theme-dark.css")  (Theme.customTheme2Css Dark)  customDark
    , maybe (builtIn "theme-light.css") (Theme.customTheme2Css Light) customLight
    ]


-- | Run in the page's head, before anything is painted: show the theme this
-- browser chose (js/theme.ts keeps it), or else the default of Settings.
themeBoot :: NoodleOS Text
themeBoot = do
  fallback <- liftIO . readTVarIO =<< asks (.theme)
  pure [i|{
  let theme = null;
  try { theme = localStorage.getItem('noodleos-theme'); } catch { /* storage is off */ }
  document.documentElement.dataset.theme = theme === 'light' || theme === 'dark' ? theme : '#{show fallback}';
}
|]


-- The production implementation uses static files embeded in the executable, while the
-- debug implementation uses path so you can hot reload frontend code.
--
-- == Content-Type header is used to specify the content type. Note it's hard to set the
-- content type dynamically with servant because the type makes an assumption of the content
-- type. This handler simply adds the correct Content-Type, and the `dedupHeadersKeepLast`
-- middleware will strip the default servant header.
--
-- == Cache-Control header is required to make sure static files are properly cached.
static :: [FilePath] -> NoodleOS (Headers '[ Header "Content-Type" String
                                          , Header "Cache-Control" String
                                          , Header "ETag" String ] ByteString)
static paths = do
  let path = L.intercalate "/" paths
  content <- case map_lookup path staticFiles of
    Just c -> pure c
    Nothing -> throwIO do HTTPError (err404 { errBody = [i|File doesn't exist|]})

  let mimetype = Mime.defaultMimeLookup (txt_pack path)
  let etag    = "\"" <> bs_unpackChars (Base64.encode (SHA256.hash content)) <> "\""
  pure
    . addHeader (bs_unpackChars mimetype)
    . addHeader "public, no-cache"
    . addHeader etag
    $ content


-- It's for PWA. More on https://developer.mozilla.org/en-US/docs/Web/Progressive_web_apps/Manifest
manifest :: NoodleOS Value
manifest = do
  let t = txt_pack
  pure $
    object
      [ "name"       .= t "noodleOS"
      , "short_name" .= t "noodleOS"
      , "start_url"  .= t "/"
      , "display"    .= t "standalone"
      , "icons" .=
          [ object
                [ "src"     .= t "/static/web-app-manifest-192x192.png"
                , "sizes"   .= t "192x192"
                , "type"    .= t "image/png"
                , "purpose" .= t "any"
                ]
          , object
                [ "src"     .= t "/static/web-app-manifest-512x512.png"
                , "sizes"   .= t "512x512"
                , "type"    .= t "image/png"
                , "purpose" .= t "maskable"
                ]
          ]
      ]
