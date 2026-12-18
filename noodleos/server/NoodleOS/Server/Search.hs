{-# LANGUAGE NamedFieldPuns #-}
module NoodleOS.Server.Search (search, searchEverywhere) where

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
import NoodleOS.Target.Types (TargetId, getTargetId)
import Control.Monad.Reader (ask)
import Data.Aeson (Value, object, (.=))
import NoodleOS.Access.Types (Right(..), allows)
import NoodleOS.Backend (TargetDisplay(..), targetDisplay)
import NoodleOS.Location qualified as Location
import NoodleOS.Env (Env(..))
import NoodleOS.FileIndex (Entry(..), FileIndex(..), Status(..))
import NoodleOS.FileIndex qualified as FileIndex
import NoodleOS.Session (TargetView(..), TargetSessionData(..), getTargetViews, isHome)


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


-- | How many files a search everywhere answers with.
answersAtMost :: Int
answersAtMost = 40


-- | Files by name, in every target the session may see: those whose name has
-- every word of `q` in it. Read from the index of names (NoodleOS.FileIndex),
-- so no storage is asked; a file is answered with only where the session may
-- list the folder it's in. `indexing` names the targets whose first walk
-- isn't over: what's in them may not be found yet.
searchEverywhere :: SessionId -> ConfirmLogin -> ConfirmRateLimitSearch -> Maybe Text -> NoodleOS Value
searchEverywhere sessionId _ _ q = do
  env    <- ask
  views  <- withSession sessionId (getTargetViews env)
  status <- readTVarIO env.fileIndex.status
  let seen  = map_fromList [ (getTargetId target, (target, td)) | TargetView target td <- views, not (isHome target) ]
      ws    = take 8 (txt_words (fromMaybe "" q))
      named target = maybe "" (.name) (targetDisplay target)
  -- More than are answered with: some may be where this session can't list.
  found <- liftIO (FileIndex.search env.fileIndex (map_keys seen) ws (answersAtMost * 10))
  pure $ object
    [ "results" .= take answersAtMost
        [ object [ "at" .= at, "in" .= named target
                 , "name" .= e.name, "dir" .= e.isDir, "mime" .= (if e.isDir then "inode/directory" else e.mime)
                 , "size" .= e.size, "modified" .= e.modified ]
        | e <- found
        , Just (target, td) <- [map_lookup e.target seen]
        , Just at     <- [Location.inside target e.path]
        , Just folder <- [Location.parent at]
        , allows td.access List (Location.pathOf folder) ]
    , "indexing" .= [ named target | (tid, (target, _)) <- map_toList seen
                    , maybe True (isNothing . (.finished)) (map_lookup tid status) ]
    ]
