-- | An SFTP session: a program speaking SFTP on its stdin and stdout (`ssh
-- host -s sftp`; OpenSSH does the connecting and signing in), and requests
-- made of it. Several may be under way at once: each is told apart by its id.
module NoodleOS.SFTP.Client
  ( Session
  , SftpError(..)
  , connect
  , disconnect
  , alive
  , supports
    -- * Requests
  , ask
  , expectOk
  , attrsOf
  , listDir
  , readBytes
  , writeBytes
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM
import Control.Exception (Exception, SomeException, bracket, finally, throwIO, try)
import Control.Monad (unless, void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32, Word64)
import NoodleOS.SFTP.Wire
import System.IO (Handle, hClose, hFlush, hSetBinaryMode)
import System.Process (CreateProcess(..), ProcessHandle, StdStream(..), createProcess, proc, terminateProcess, waitForProcess)
import System.Timeout (timeout)


data Session = Session
  { input      :: Handle
  , process    :: ProcessHandle
  , writeLock  :: MVar ()
  , nextId     :: TVar Word32
  , pending    :: TVar (Map Word32 (TMVar (Maybe Reply)))   -- ^ Nothing: the session ended first
  , ended      :: TVar Bool
  , extensions :: [ByteString]
  }


data SftpError
  = Refused Word32 Text      -- ^ the server's status, and what it said
  | Gone Text                -- ^ no session: it couldn't start, or ended
  deriving Show

instance Exception SftpError


-- | Start the program and shake hands. What it writes to stderr goes to ours
-- (ssh says there why it couldn't connect).
connect :: FilePath -> [String] -> IO Session
connect program args = do
  started <- try (createProcess (proc program args) { std_in = CreatePipe, std_out = CreatePipe, std_err = Inherit })
  (hin, hout, ph) <- case started of
    Right (Just hin, Just hout, _, ph) -> pure (hin, hout, ph)
    Right _ -> throwIO (Gone "no pipes")
    Left (e :: SomeException) -> throwIO (Gone ("can't start " <> T.pack program <> ": " <> T.pack (show e)))
  hSetBinaryMode hin True
  hSetBinaryMode hout True
  BS.hPut hin encodeInit >> hFlush hin
  -- Signing in may wait on the network: half a minute, then it isn't coming.
  hello <- timeout (30 * 1000000) (readPacket hout)
  extensions <- case hello >>= (>>= decodeVersion) of
    Just (_, exts) -> pure exts
    Nothing -> do
      terminateProcess ph
      throwIO (Gone "couldn't connect, or sign in (see the plugin's log for what ssh said)")
  s <- Session hin ph <$> newMVar () <*> newTVarIO 1 <*> newTVarIO Map.empty <*> newTVarIO False <*> pure extensions
  _ <- forkIO (readLoop s hout `finally` end s)
  pure s


-- | Does the server have this extension (e.g. "statvfs@openssh.com")?
supports :: Session -> ByteString -> Bool
supports s name = name `elem` s.extensions


alive :: Session -> IO Bool
alive s = not <$> readTVarIO s.ended


disconnect :: Session -> IO ()
disconnect s = do
  _ <- try (hClose s.input) :: IO (Either SomeException ())
  terminateProcess s.process
  void (waitForProcess s.process)


-- | A packet's payload; Nothing at the end of the stream.
readPacket :: Handle -> IO (Maybe ByteString)
readPacket h = do
  header <- BS.hGet h 4
  if BS.length header < 4 then pure Nothing else do
    let len = BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 header :: Int
    -- OpenSSH sends at most 256 KiB; more is not SFTP.
    if len > 1024 * 1024 then pure Nothing else do
      payload <- BS.hGet h len
      pure (if BS.length payload < len then Nothing else Just payload)


readLoop :: Session -> Handle -> IO ()
readLoop s h = readPacket h >>= \case
  Nothing -> pure ()
  Just payload -> do
    case decodeReply payload of
      Just (rid, reply) -> atomically do
        waiting <- readTVar s.pending
        mapM_ (\v -> putTMVar v (Just reply)) (Map.lookup rid waiting)
        writeTVar s.pending (Map.delete rid waiting)
      Nothing -> pure ()   -- a kind of packet this doesn't know: nothing waits for it
    readLoop s h


-- | The session is over: whoever waits is told.
end :: Session -> IO ()
end s = do
  atomically do
    writeTVar s.ended True
    waiting <- readTVar s.pending
    mapM_ (\v -> tryPutTMVar v Nothing) waiting
    writeTVar s.pending Map.empty
  _ <- try (hClose s.input) :: IO (Either SomeException ())
  void (waitForProcess s.process)


-- | A request, and its answer.
ask :: Session -> Request -> IO Reply
ask s request = do
  (rid, answer) <- atomically do
    over <- readTVar s.ended
    when over (throwSTM (Gone "the connection ended"))
    rid <- readTVar s.nextId
    writeTVar s.nextId (rid + 1)
    v <- newEmptyTMVar
    modifyTVar' s.pending (Map.insert rid v)
    pure (rid, v)
  sent <- try (withMVar s.writeLock \_ -> BS.hPut s.input (encodeRequest rid request) >> hFlush s.input)
  case sent of
    Left (_ :: SomeException) -> throwIO (Gone "the connection ended")
    Right () -> atomically (readTMVar answer) >>= maybe (throwIO (Gone "the connection ended")) pure


-- | A request answered with only whether it worked.
expectOk :: Session -> Request -> IO ()
expectOk s request = ask s request >>= \case
  Status code _ | code == statusOk -> pure ()
  other -> unexpected other


unexpected :: Reply -> IO a
unexpected = \case
  Status code said -> throwIO (Refused code said)
  _                -> throwIO (Refused 4 "the server answered with something else")


-- | A file's attributes, following a link (`Stat`) or not (`LStat`).
attrsOf :: Session -> Request -> IO Attrs
attrsOf s request = ask s request >>= \case
  AttrsOf a -> pure a
  other     -> unexpected other


-- | Everything in a folder (but "." and ".."), with what the listing says of each.
listDir :: Session -> ByteString -> IO [(ByteString, Attrs)]
listDir s path = withHandle s (OpenDir path) \h -> do
  let more acc = ask s (ReadDir h) >>= \case
        Names ns -> more (acc <> ns)
        Status code _ | code == statusEof -> pure acc
        other -> unexpected other
  filter (\(name, _) -> name /= "." && name /= "..") <$> more []


withHandle :: Session -> Request -> (ByteString -> IO a) -> IO a
withHandle s open = bracket acquire release
  where
    acquire = ask s open >>= \case
      Handle h -> pure h
      other    -> unexpected other
    -- The session may have ended meanwhile: then there's nothing to close.
    release h = void (try (ask s (Close h)) :: IO (Either SftpError Reply))


-- | As much as is asked for at once: OpenSSH answers with at most this.
chunk :: Word32
chunk = 128 * 1024


-- | A file's bytes from `offset`, at most `len` of them, handed over in order.
readBytes :: Session -> ByteString -> Word64 -> Maybe Word64 -> (ByteString -> IO ()) -> IO ()
readBytes s path offset len send = withHandle s (Open path Reading) \h -> do
  let loop at left = unless (left == Just 0) do
        let want = maybe chunk (fromIntegral . min (fromIntegral chunk)) left
        ask s (Read h at want) >>= \case
          Data bytes | BS.null bytes -> pure ()
                     | otherwise -> do
                         send bytes
                         let n = fromIntegral (BS.length bytes)
                         loop (at + n) (subtract n <$> left)
          Status code _ | code == statusEof -> pure ()
          other -> unexpected other
  loop offset len


-- | Write a file from the pieces `next` gives, until it gives none.
writeBytes :: Session -> ByteString -> OpenFor -> IO (Maybe ByteString) -> IO ()
writeBytes s path why next = withHandle s (Open path why) \h -> do
  let put at bytes = unless (BS.null bytes) do
        let (now, later) = BS.splitAt (fromIntegral chunk) bytes
        expectOk s (Write h at now)
        put (at + fromIntegral (BS.length now)) later
      loop at = next >>= \case
        Nothing    -> pure ()
        Just bytes -> put at bytes >> loop (at + fromIntegral (BS.length bytes))
  loop 0
