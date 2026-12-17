-- | noodleos-gdrive: Google Drive for noodleOS, as a backend plugin.
--
-- > noodleos-gdrive                          serve noodleOS (it starts this itself)
-- > noodleos-gdrive login CLIENT.json OUT    sign in, saving a credentials file
module Main (main) where

import NoodleOS.GDrive.Login (login, readClient)
import NoodleOS.GDrive.Plugin (newEnv, plugin)
import NoodleOS.Sidecar.Plugin (runPlugin)
import Network.HTTP.Client.TLS (newTlsManager)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode(..), hPutStrLn, hSetBuffering, stderr, stdout)


main :: IO ()
main = getArgs >>= \case
  [] -> do
    manager <- newTlsManager
    env <- newEnv manager
    runPlugin (plugin env)
  ["login", clientFile, out] -> do
    hSetBuffering stdout LineBuffering   -- the link shows at once, even piped
    manager <- newTlsManager
    client <- readClient clientFile
    login manager client out
  _ -> do
    hPutStrLn stderr $ unlines
      [ "usage: noodleos-gdrive                          (noodleOS starts it: see [[backend_plugin]])"
      , "       noodleos-gdrive login CLIENT.json OUT    sign in to Google, saving credentials to OUT"
      , ""
      , "CLIENT.json is an OAuth client of type \"Desktop app\" from the Google Cloud console,"
      , "with the Drive API enabled for its project."
      ]
    exitFailure
