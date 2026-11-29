module Filehub.Server.Search where

import Filehub.Prelude
import Filehub.Handler (ConfirmLogin, ConfirmRateLimitSearch(..))
import Filehub.Monad
import Filehub.Orphan ()
import Filehub.Session (SessionId(..), getDisplay, makeStorageForTargetId, withSession, Storage(..))
import Filehub.Server.Util (withQueryParam)
import Filehub.Template (runTemplate, makeTemplateContext)
import Filehub.Template.Desktop qualified as Template.Desktop
import Filehub.Template.Mobile qualified as Template.Mobile
import Filehub.Template.Common qualified as Template
import Filehub.Types (Display (..), SearchWord)
import Lucid hiding (for_)
import Prelude hiding (init, readFile)
import Target.Types (TargetId)


search :: SessionId -> ConfirmLogin -> ConfirmRateLimitSearch -> Maybe TargetId -> SearchWord -> Filehub (Html ())
search sessionId _ _ mTargetId searchWord = do
  targetId <- withQueryParam mTargetId
  join $ withSession sessionId \s -> do
    display <- getDisplay s
    pure do
      ctx     <- makeTemplateContext sessionId targetId
      storage <- makeStorageForTargetId sessionId targetId
      files   <- storage.lsCwd
      case display of
        Mobile    -> pure $ runTemplate ctx (Template.search searchWord files Template.Mobile.table)
        Desktop   -> pure $ runTemplate ctx (Template.search searchWord files Template.Desktop.table)
        NoDisplay -> error "impossible"
