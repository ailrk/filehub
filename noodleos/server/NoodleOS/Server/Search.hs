module NoodleOS.Server.Search where

import NoodleOS.Prelude
import NoodleOS.Server.Handler (ConfirmLogin, ConfirmRateLimitSearch(..))
import NoodleOS.Monad
import NoodleOS.Session (SessionId(..), getDisplay, withSession, lsCurrentDir)
import NoodleOS.Server.Util (withQueryParam)
import NoodleOS.Template (runTemplate, makeTemplateContext, TemplateContext(..))
import NoodleOS.Template.Desktop qualified as Template.Desktop
import NoodleOS.Template.Mobile qualified as Template.Mobile
import NoodleOS.Template.Common qualified as Template
import NoodleOS.Types (Display (..), SearchWord)
import Lucid hiding (for_)
import Prelude hiding (init, readFile)
import NoodleOS.Target.Types (TargetId)


search :: SessionId -> ConfirmLogin -> ConfirmRateLimitSearch -> Maybe TargetId -> SearchWord -> NoodleOS (Html ())
search sessionId _ _ mTargetId searchWord = do
  targetId <- withQueryParam mTargetId
  join $ withSession sessionId \s -> do
    display <- getDisplay s
    pure do
      ctx     <- makeTemplateContext sessionId targetId
      files   <- lsCurrentDir ctx.currentTarget
      case display of
        Mobile    -> pure $ runTemplate ctx (Template.search searchWord files Template.Mobile.table)
        Desktop   -> pure $ runTemplate ctx (Template.search searchWord files Template.Desktop.table)
        NoDisplay -> error "impossible"
