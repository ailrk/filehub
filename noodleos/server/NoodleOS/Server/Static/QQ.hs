{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE CPP #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2026-present Jinyang yao
--
-- The template haskell used here slow down the language server drastically.
-- We pull it into its own module to avoid bad dev performance.


module NoodleOS.Server.Static.QQ (staticFiles) where

import NoodleOS.Prelude
import Data.FileEmbed qualified as FileEmbed
import Prelude hiding (init, readFile)

#ifdef DEBUG
import GHC.IO.Unsafe (unsafePerformIO)
import System.Directory (doesDirectoryExist)
#endif


-- | Static files are embeded into the final excutable. The key is the path of the file.
--   e.g main.js -> (data/noodleos/main.js)
staticFiles :: Map FilePath ByteString

-- It's very slow to run template haskell with repl.
#ifdef DEBUG
-- Read from the package's data/noodleos: GHCi runs in noodleos/, `cabal run` in
-- the repository, so it's looked for from both.
staticFiles = unsafePerformIO do
  inPackage <- doesDirectoryExist "data/noodleos"
  map_fromList <$> FileEmbed.getDir (if inPackage then "data/noodleos" else "noodleos/data/noodleos")

#else
staticFiles = map_fromList $(FileEmbed.makeRelativeToProject "data/noodleos" >>= FileEmbed.embedDir)
#endif



