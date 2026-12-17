{-# LANGUAGE NamedFieldPuns #-}
module Filehub.Template
  ( TemplateContext(..)
  , Template
  , runTemplate
  , makeTemplateContext
  )
  where

import Filehub.Prelude
import Control.Monad.Reader (ReaderT, runReader, asks, MonadReader (..))
import Data.ClientPath (AbsPath, Root)
import Filehub.Auth.Types (OIDCAuthProviders)
import Filehub.Users qualified as Users
import Filehub.Env qualified as Env
import Filehub.Locale (Locale)
import Filehub.Monad (Filehub)
import Filehub.Plugin (StaticPlugin, PluginJsFile)
import Filehub.Session (Session(..), SessionId, TargetView(..), getRoot, getTarget, getTargetViews, Selected, Layout, ControlPanelState, withSession, getDisplay, getControlPanelState, TargetSessionData(..), getAllSelected)
import Filehub.Session qualified as Session
import Target.Types (TargetId)
import Filehub.Sort (SortFileBy)
import Filehub.Theme (Theme)
import Filehub.Types (Display(..), Env)


-- | A Template context type that capture all useful information to render
-- a HTML.
--
-- == On laziness
--   All fields are lazy. Most of these fields are from a session which requires a
--   Map lookup with a sessionId, if the record is strict, we need to perform lookup for
--   every field even when we don't need them. Being lazy means we pay exactly what we
--   need, which is pretty good.
data TemplateContext = TemplateContext
  { readOnly          :: ~Bool
  , noLogin           :: ~Bool
  , needsSetup        :: ~Bool    -- ^ there's no admin yet: the login page is the setup page (Filehub.Users)
  , display           :: ~Display
  , sidebarCollapsed  :: ~Bool
  , layout            :: ~Layout
  , theme             :: ~Theme
  , selected          :: ~Selected
  , sortedBy          :: ~SortFileBy
  , locale            :: ~Locale
  , state             :: ~ControlPanelState
  , currentDir        :: ~AbsPath
  , currentTarget     :: ~TargetView
  , root              :: ~Root
  , oidcAuthProviders :: ~OIDCAuthProviders
  , plugins           :: ~[StaticPlugin]
  , pluginJsFiles     :: ~[PluginJsFile]
  }


runTemplate :: TemplateContext -> Template a -> a
runTemplate ctx = flip runReader ctx


type Template = ReaderT TemplateContext Identity


makeTemplateContext :: SessionId -> TargetId -> Filehub TemplateContext
makeTemplateContext sessionId targetId = do
  env <- ask
  readOnly          <- asks (.readOnly)
  noLogin           <- Env.hasNoLogin <$> ask @Env
  needsSetup        <- Users.needsSetup
  oidcAuthProviders <- asks (.oidcAuthProviders)
  plugins           <- readTVarIO =<< asks (.plugins)
  pluginJsFiles     <- Session.pluginJsFilesFor sessionId

  withSession sessionId \s -> do
    display       <- getDisplay s
    root          <- getRoot env s targetId
    currentTarget <- getTarget env s targetId
    targetViews   <- getTargetViews env s
    allSelected   <- getAllSelected targetViews
    state         <- getControlPanelState allSelected s
    sortedBy      <- readTVar currentTarget.sessionData.sortedFileBy
    selected      <- readTVar currentTarget.sessionData.selected
    currentDir    <- readTVar currentTarget.sessionData.currentDir
    pure TemplateContext
      { readOnly           = readOnly
      , noLogin            = noLogin
      , needsSetup         = needsSetup
      , display            = display
      , sidebarCollapsed   = s.sidebarCollapsed
      , layout             = s.layout
      , theme              = s.theme
      , sortedBy           = sortedBy
      , selected           = selected
      , state              = state
      , root               = root
      , locale             = s.locale
      , currentDir         = currentDir
      , currentTarget      = currentTarget
      , oidcAuthProviders  = oidcAuthProviders
      , plugins            = plugins
      , pluginJsFiles      = pluginJsFiles
      }
