-- | SFTP's packets (protocol version 3, the one OpenSSH speaks:
-- draft-ietf-secsh-filexfer-02): building requests, reading replies. Pure.
--
-- A packet is a length, a type, and for everything after the handshake the
-- id of the request it belongs to; then what the type says.
module NoodleOS.SFTP.Wire
  ( -- * Requests
    Request(..)
  , OpenFor(..)
  , encodeInit
  , encodeRequest
    -- * Replies
  , Reply(..)
  , Attrs(..)
  , FileType(..)
  , fileType
  , decodeVersion
  , decodeReply
    -- * Status codes
  , statusOk, statusEof, statusNoSuchFile, statusPermissionDenied
    -- * OpenSSH's extensions
  , StatVfs(..)
  , decodeStatVfs
  ) where

import Data.Bits ((.&.), (.|.), testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, byteString, toLazyByteString, word32BE, word64BE, word8)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE
import Data.Word (Word32, Word64, Word8)


-- | What a file is opened for.
data OpenFor
  = Reading
  | Replacing     -- ^ made if it isn't there, emptied if it is
  | Creating      -- ^ made, or refused if it's there

data Request
  = Open ByteString OpenFor
  | Close ByteString
  | Read ByteString Word64 Word32          -- ^ handle, offset, how much
  | Write ByteString Word64 ByteString
  | LStat ByteString
  | Stat ByteString
  | OpenDir ByteString
  | ReadDir ByteString
  | Remove ByteString
  | MkDir ByteString
  | RmDir ByteString
  | RealPath ByteString
  | Rename ByteString ByteString
  | ReadLink ByteString
  | SymLink ByteString ByteString          -- ^ the link to make, what it points to
  | Extended ByteString [ByteString]       -- ^ an extension by name, with paths


-- | The first packet: the version spoken.
encodeInit :: ByteString
encodeInit = packet 1 (word32BE 3)


encodeRequest :: Word32 -> Request -> ByteString
encodeRequest rid = \case
  Open path why      -> req 3 (str path <> word32BE (flags why) <> noAttrs)
  Close h            -> req 4 (str h)
  Read h off len     -> req 5 (str h <> word64BE off <> word32BE len)
  Write h off piece  -> req 6 (str h <> word64BE off <> str piece)
  LStat path         -> req 7 (str path)
  OpenDir path       -> req 11 (str path)
  ReadDir h          -> req 12 (str h)
  Remove path        -> req 13 (str path)
  MkDir path         -> req 14 (str path <> noAttrs)
  RmDir path         -> req 15 (str path)
  RealPath path      -> req 16 (str path)
  Stat path          -> req 17 (str path)
  Rename from to     -> req 18 (str from <> str to)
  ReadLink path      -> req 19 (str path)
  -- OpenSSH takes these the other way round from the draft: what it points to, then the link.
  SymLink link to    -> req 20 (str to <> str link)
  Extended name args -> req 200 (str name <> foldMap str args)
  where
    req ty body = packet ty (word32BE rid <> body)
    noAttrs = word32BE 0
    flags = \case
      Reading   -> 0x01
      Replacing -> 0x02 .|. 0x08 .|. 0x10          -- write, create, truncate
      Creating  -> 0x02 .|. 0x08 .|. 0x20          -- write, create, exclusive


packet :: Word8 -> Builder -> ByteString
packet ty body = LBS.toStrict (toLazyByteString (word32BE (fromIntegral (BS.length payload)) <> byteString payload))
  where payload = LBS.toStrict (toLazyByteString (word8 ty <> body))


str :: ByteString -> Builder
str s = word32BE (fromIntegral (BS.length s)) <> byteString s


------------------------------------------------------------
-- Replies

data Attrs = Attrs
  { size  :: Maybe Word64
  , perms :: Maybe Word32     -- ^ the mode: what kind of file, and who may do what
  , atime :: Maybe Word32     -- ^ seconds since 1970
  , mtime :: Maybe Word32
  } deriving (Show, Eq)

data FileType = File | Directory | Link | Other
  deriving (Show, Eq)

-- | What kind of file the mode says; a server that doesn't say is taken to mean a file.
fileType :: Attrs -> FileType
fileType a = case maybe 0o100000 (.&. 0o170000) a.perms of
  0o040000 -> Directory
  0o120000 -> Link
  0o100000 -> File
  _        -> Other

data Reply
  = Status Word32 Text
  | Handle ByteString
  | Data ByteString
  | Names [(ByteString, Attrs)]
  | AttrsOf Attrs
  | ExtendedReply ByteString      -- ^ the rest of the packet: the extension says what it is
  deriving (Show, Eq)

statusOk, statusEof, statusNoSuchFile, statusPermissionDenied :: Word32
statusOk               = 0
statusEof              = 1
statusNoSuchFile       = 2
statusPermissionDenied = 3


-- | The server's answer to `encodeInit` (a packet's payload): its version,
-- and the extensions it has.
decodeVersion :: ByteString -> Maybe (Word32, [ByteString])
decodeVersion payload = run payload do
  ty <- byte
  if ty /= 2 then failed else do
    version <- word32
    exts <- many' ((,) <$> string <*> string)
    pure (version, map fst exts)


-- | A reply (a packet's payload): the request it answers, and the answer.
decodeReply :: ByteString -> Maybe (Word32, Reply)
decodeReply payload = run payload do
  ty  <- byte
  rid <- word32
  reply <- case ty of
    101 -> Status <$> word32 <*> (TE.decodeUtf8With TE.lenientDecode <$> (string `orElse` pure ""))
    102 -> Handle <$> string
    103 -> Data <$> string
    104 -> do
      n <- word32
      Names <$> times n ((,) <$> string <* string <*> attrs)   -- the name, a listing line (unused), its attributes
    105 -> AttrsOf <$> attrs
    201 -> ExtendedReply <$> rest
    _   -> failed
  pure (rid, reply)


attrs :: Get Attrs
attrs = do
  flags <- word32
  size  <- whenBit flags 0 word64
  _     <- whenBit flags 1 (word32 *> word32)                 -- uid, gid
  perms <- whenBit flags 2 word32
  times' <- whenBit flags 3 ((,) <$> word32 <*> word32)
  _     <- whenBit flags 31 (word32 >>= \n -> times n (string *> string))
  pure Attrs { size, perms, atime = fst <$> times', mtime = snd <$> times' }
  where whenBit flags bit g = if testBit flags bit then Just <$> g else pure Nothing


-- | The answer to statvfs@openssh.com.
data StatVfs = StatVfs
  { fragmentSize :: Word64
  , blocks       :: Word64    -- ^ in fragments
  , blocksFree   :: Word64
  } deriving (Show, Eq)

decodeStatVfs :: ByteString -> Maybe StatVfs
decodeStatVfs payload = run payload do
  _bsize  <- word64
  frsize  <- word64
  blocks  <- word64
  bfree   <- word64
  pure StatVfs { fragmentSize = frsize, blocks, blocksFree = bfree }


------------------------------------------------------------
-- Reading bytes

newtype Get a = Get (ByteString -> Maybe (a, ByteString))

instance Functor Get where
  fmap f (Get g) = Get \s -> (\(a, r) -> (f a, r)) <$> g s

instance Applicative Get where
  pure a = Get \s -> Just (a, s)
  Get f <*> Get g = Get \s -> f s >>= \(h, r) -> g r >>= \(a, r') -> Just (h a, r')

instance Monad Get where
  Get g >>= k = Get \s -> g s >>= \(a, r) -> let Get h = k a in h r

run :: ByteString -> Get a -> Maybe a
run s (Get g) = fst <$> g s

failed :: Get a
failed = Get (const Nothing)

orElse :: Get a -> Get a -> Get a
orElse (Get a) (Get b) = Get \s -> maybe (b s) Just (a s)

rest :: Get ByteString
rest = Get \s -> Just (s, BS.empty)

byte :: Get Word8
byte = Get BS.uncons

bytes :: Int -> Get ByteString
bytes n = Get \s -> if BS.length s < n then Nothing else Just (BS.splitAt n s)

word32 :: Get Word32
word32 = BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 <$> bytes 4

word64 :: Get Word64
word64 = BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 <$> bytes 8

string :: Get ByteString
string = word32 >>= bytes . fromIntegral

times :: Word32 -> Get a -> Get [a]
times n g = mapM (const g) [1 .. n]

-- | As many as there are, to the end.
many' :: Get a -> Get [a]
many' g = ((:) <$> g <*> many' g) `orElse` pure []
