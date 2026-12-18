{-# LANGUAGE TemplateHaskell #-}
-- | The Users tool (data/users.js): JavaScript built into noodleOS, put in the
-- page wherever there are logins. Everyone sees who's here and the rooms
-- (NoodleOS.Server.People); an admin also manages users and grants
-- (NoodleOS.Server.Admin).
module NoodleOS.UsersPlugin (usersPluginFile) where

import NoodleOS.Prelude
import Data.FileEmbed qualified as FileEmbed
import NoodleOS.Plugin (PluginJsFile(..))


usersPluginFile :: PluginJsFile
usersPluginFile = PluginJsFile
  { file   = "users.js (built in)"
  , source = Right (txt_decode $(FileEmbed.makeRelativeToProject "data/users.js" >>= FileEmbed.embedFile))
  }
