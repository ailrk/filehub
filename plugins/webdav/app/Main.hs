-- | noodleos-webdav: WebDAV for noodleOS, as a backend plugin. noodleOS starts
-- it itself (see [[backend_plugin]] in the README).
module Main (main) where

import NoodleOS.Sidecar.Plugin (runPluginOn)
import NoodleOS.WebDAV.Plugin (newEnv, plugin)
import System.IO (stdin, stdout)


main :: IO ()
main = newEnv >>= \env -> runPluginOn stdin stdout (pure . plugin env)
