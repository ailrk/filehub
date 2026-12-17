{-# LANGUAGE TemplateHaskell #-}
-- | The admin plugin (data/admin.js): JavaScript built into noodleOS, put in
-- the page only for admins. It manages users and grants (NoodleOS.Server.Admin).
module NoodleOS.AdminPlugin (adminPluginFile) where

import NoodleOS.Prelude
import Data.FileEmbed qualified as FileEmbed
import NoodleOS.Plugin (PluginJsFile(..))


adminPluginFile :: PluginJsFile
adminPluginFile = PluginJsFile
  { file   = "admin.js (built in)"
  , source = Right (txt_decode $(FileEmbed.makeRelativeToProject "data/admin.js" >>= FileEmbed.embedFile))
  }
