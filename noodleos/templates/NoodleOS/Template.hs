{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NamedFieldPuns #-}
module NoodleOS.Template
  ( TemplateContext(..)
  , Template
  , runTemplate
  , makeTemplateContext
  )
  where

import NoodleOS.Prelude
import Control.Monad.Reader (ReaderT, runReader, asks, MonadReader (..))
import Data.ClientPath (AbsPath, Root)
import NoodleOS.Auth.Types (OIDCAuthProviders)
import NoodleOS.Setup qualified as Setup
import NoodleOS.Env qualified as Env
import NoodleOS.Locale (Locale)
import NoodleOS.Template.Say (Saying, saying)
import NoodleOS.Monad (NoodleOS)
import NoodleOS.Plugin (PluginJsFile)
import NoodleOS.Session (Session(..), SessionId, TargetView(..), getRoot, getTarget, getTargetViews, Selected, Layout, ControlPanelState, withSession, getDisplay, getControlPanelState, TargetSessionData(..), getAllSelected)
import NoodleOS.Session qualified as Session
import NoodleOS.Target.Types (TargetId)
import NoodleOS.Sort (SortFileBy)
import NoodleOS.Types (Display(..), Env)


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
  , needsSetup        :: ~Bool    -- ^ there's no admin yet: the login page is the setup page (NoodleOS.Setup)
  , display           :: ~Display
  , sidebarCollapsed  :: ~Bool
  , layout            :: ~Layout
  , selected          :: ~Selected
  , sortedBy          :: ~SortFileBy
  , locale            :: ~Locale
  , state             :: ~ControlPanelState
  , currentDir        :: ~AbsPath
  , currentTarget     :: ~TargetView
  , root              :: ~Root
  , oidcAuthProviders :: ~OIDCAuthProviders
  , pluginJsFiles     :: ~[PluginJsFile]
  }


-- | Draw a template for a session: in the session's language (NoodleOS.Template.Say).
runTemplate :: TemplateContext -> (Saying => Template a) -> a
runTemplate ctx template = saying ctx.locale (runReader template ctx)


type Template = ReaderT TemplateContext Identity


makeTemplateContext :: SessionId -> TargetId -> NoodleOS TemplateContext
makeTemplateContext sessionId targetId = do
  env <- ask
  readOnly          <- asks (.readOnly)
  noLogin           <- Env.hasNoLogin <$> ask @Env
  needsSetup        <- Setup.needsSetup
  oidcAuthProviders <- asks (.oidcAuthProviders)
  pluginJsFiles     <- Session.pluginJsFiles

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
      , sortedBy           = sortedBy
      , selected           = selected
      , state              = state
      , root               = root
      , locale             = s.locale
      , currentDir         = currentDir
      , currentTarget      = currentTarget
      , oidcAuthProviders  = oidcAuthProviders
      , pluginJsFiles      = pluginJsFiles
      }
