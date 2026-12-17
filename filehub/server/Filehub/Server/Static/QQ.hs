{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE CPP #-}
-- |
-- Maintainer  :  jimmy@ailrk.com
-- Copyright   :  (c) 2026-present Jinyang yao
--
-- The template haskell used here slow down the language server drastically.
-- We pull it into its own module to avoid bad dev performance.


module Filehub.Server.Static.QQ (staticFiles) where

import Filehub.Prelude
import Data.FileEmbed qualified as FileEmbed
import Prelude hiding (init, readFile)

#ifdef DEBUG
import GHC.IO.Unsafe (unsafePerformIO)
import System.Directory (doesDirectoryExist)
#endif


-- | Static files are embeded into the final excutable. The key is the path of the file.
--   e.g main.js -> (data/filehub/main.js)
staticFiles :: Map FilePath ByteString

-- It's very slow to run template haskell with repl.
#ifdef DEBUG
-- Read from the package's data/filehub: GHCi runs in filehub/, `cabal run` in
-- the repository, so it's looked for from both.
staticFiles = unsafePerformIO do
  inPackage <- doesDirectoryExist "data/filehub"
  map_fromList <$> FileEmbed.getDir (if inPackage then "data/filehub" else "filehub/data/filehub")

#else
staticFiles = map_fromList $(FileEmbed.makeRelativeToProject "data/filehub" >>= FileEmbed.embedDir)
#endif



