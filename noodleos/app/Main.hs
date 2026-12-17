module Main (main) where

import NoodleOS.Prelude
import NoodleOS qualified
import GHC.Stack (whoCreated)
import Control.Exception (SomeException(..))


main :: IO ()
main = do
  NoodleOS.main `catch` \e@SomeException {} -> do -- neat trick to get stack trace.
    mapM_ putStrLn =<< whoCreated e
    throwIO e
