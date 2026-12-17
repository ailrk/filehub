{-# LANGUAGE TemplateHaskell #-}
-- | The admin plugin (data/admin.js): JavaScript built into Filehub, put in
-- the page only for admins. It manages users and grants (Filehub.Server.Admin).
module Filehub.AdminPlugin (adminPluginFile) where

import Filehub.Prelude
import Data.FileEmbed qualified as FileEmbed
import Filehub.Plugin (PluginJsFile(..))


adminPluginFile :: PluginJsFile
adminPluginFile = PluginJsFile
  { file   = "admin.js (built in)"
  , source = Right (txt_decode $(FileEmbed.makeRelativeToProject "data/admin.js" >>= FileEmbed.embedFile))
  }
