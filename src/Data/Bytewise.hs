{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

-- |
-- Module      : Data.Bytewise
-- Description : A small binary serializer over strict byte strings
--
-- Values written to bytes and read back, with one class, 'Serial'.
--
-- A writer, a t'Put', knows how many bytes it writes before it writes them:
-- 'byteSize' gives the count, the bytes are taken in one piece of exactly that
-- length, and the writer fills it in one pass. A type may give 'byteSize' as a
-- formula; otherwise the writer is run once to count its bytes, which
-- touches no memory.
--
-- A reader, a t'Get', walks a strict byte string by its offset. It is pure: a
-- failure is a value, 'Left' with a message, never an exception.
--
-- The instances of the types of @base@ and @bytestring@ write the same
-- bytes as those of the @persist@ package 1.0: numbers little-endian, a list
-- as its length in 8 bytes then its elements, a byte string as its length in
-- 8 bytes then its bytes, a sum type as the number of its constructor in one
-- byte then its fields.
--
-- Little-endian numbers do not sort as their bytes do. Where the order of the
-- bytes matters, as in the keys of a sorted database, write a number that is
-- not negative with 'putBE', or give its field the type t'BigEndian'.
--
-- To write a list or an optional value in a form other than that of its
-- instance, use 'putListOf' and 'putMaybeOf', which take the writer of the
-- value inside, and read it back with 'getListOf' and 'getMaybeOf'.
module Data.Bytewise
  ( -- * The class
    Serial (..),
    encode,
    encodeLazy,
    decode,

    -- * Numbers of a fixed width
    Fixed (..),
    BigEndian (..),
    LittleEndian (..),

    -- * Writing
    Put,
    runPut,
    runPutLazy,
    runPutSized,
    putSize,
    putByteString,
    putShortByteString,
    putMaybeOf,
    putListOf,
    putWith,
    putInto,

    -- * Reading
    Get,
    runGet,
    runGetFailure,
    Failure (..),
    describeFailure,
    getBytes,
    getByteString,
    getShortByteString,
    getWith,
    getMaybeOf,
    getListOf,
    skip,
    remaining,
    isEmpty,
    eof,
    lookAhead,
    tryGet,
    isolate,
  )
where

import Control.Monad (unless, when)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Lazy qualified as L
import Data.ByteString.Short (ShortByteString)
import Data.ByteString.Short qualified as SBS
import Data.ByteString.Short.Internal qualified as SBI
import Data.ByteString.Unsafe qualified as BU
import Data.Char (chr, ord)
import Data.Int (Int16, Int32, Int64, Int8)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Word (Word16, Word32, Word64, Word8, byteSwap16, byteSwap32, byteSwap64)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (Storable, peekByteOff, poke)
import GHC.ByteOrder qualified as Host
import GHC.Exts (Addr#, Int (I#), Int#, Ptr (Ptr), RealWorld, State#, isTrue#, oneShot, plusAddr#, runRW#, (+#), (==#), (>#))
import GHC.Float (castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble)
import GHC.ForeignPtr (unsafeWithForeignPtr)
import GHC.IO (IO (IO))
import Numeric.Natural (Natural)

--------------------------------------------------------------------------------
-- The class

-- | A type whose values are written to bytes and read back.
--
-- 'get' must read what 'put' writes, and 'byteSize' must be the number of bytes
-- that 'put' writes: 'encode' takes exactly that many, and a writer that
-- writes more or fewer is an 'error', never a short or a corrupt value.
class Serial a where
  -- | Write a value.
  put :: a -> Put ()

  -- | Read a value from the start of the input, leaving what follows it.
  get :: Get a

  -- | The number of bytes that 'put' writes. By default 'put' is run once
  -- to count them ('putSize'); a type whose size is a formula gives it, so
  -- that 'encode' does not walk the value twice.
  byteSize :: a -> Int
  byteSize = putSize . put
  {-# INLINE byteSize #-}

-- | The bytes of a value: one piece of memory of the length 'byteSize' gives,
-- filled by 'put'.
encode :: (Serial a) => a -> ByteString
encode x = runPutSized (byteSize x) (put x)
{-# INLINE encode #-}

-- | 'encode', as a lazy byte string of one chunk.
encodeLazy :: (Serial a) => a -> L.ByteString
encodeLazy = L.fromStrict . encode
{-# INLINE encodeLazy #-}

-- | Read a value from the start of the bytes. Bytes left over after it are
-- not an error; to refuse them, read 'eof' after the value.
decode :: (Serial a) => ByteString -> Either String a
decode = runGet get
{-# INLINE decode #-}

--------------------------------------------------------------------------------
-- Writing

-- | Where a writer writes: nowhere, when it only counts its bytes, or the
-- buffer that starts at the address and holds the number of bytes given.
-- A write that does not fit in the buffer is not made, but its bytes are
-- counted, so that the offset at the end tells whether all of them fit.
data Target = Counting | Buffer Addr# Int#

-- | A writer of bytes, with a result (almost always @()@). It runs in one
-- of two ways, to count its bytes or to write them. The offset it threads
-- is the number of bytes written so far.
newtype Put a = Put
  { unPut :: Target -> Int# -> State# RealWorld -> (# State# RealWorld, Int#, a #)
  }

-- | A writer from its function, which runs once each time the writer
-- runs. Telling GHC so ('oneShot') lets it run a writer built in a loop,
-- such as 'mapM_' of a list, without a closure for each step.
mkPut :: (Target -> Int# -> State# RealWorld -> (# State# RealWorld, Int#, a #)) -> Put a
mkPut f = Put (oneShot (\t -> oneShot (\o -> oneShot (\s -> f t o s))))
{-# INLINE mkPut #-}

instance Functor Put where
  fmap f (Put m) = mkPut $ \t o s -> case m t o s of
    (# s', o', x #) -> let !y = f x in (# s', o', y #)
  {-# INLINE fmap #-}

instance Applicative Put where
  pure x = mkPut $ \_ o s -> (# s, o, x #)
  {-# INLINE pure #-}
  Put mf <*> Put mx = mkPut $ \t o s -> case mf t o s of
    (# s', o', f #) -> case mx t o' s' of
      (# s'', o'', x #) -> let !y = f x in (# s'', o'', y #)
  {-# INLINE (<*>) #-}
  liftA2 f (Put ma) (Put mb) = mkPut $ \t o s -> case ma t o s of
    (# s', o', a #) -> case mb t o' s' of
      (# s'', o'', b #) -> let !y = f a b in (# s'', o'', y #)
  {-# INLINE liftA2 #-}
  Put ma *> Put mb = mkPut $ \t o s -> case ma t o s of
    (# s', o', _ #) -> mb t o' s'
  {-# INLINE (*>) #-}

instance Monad Put where
  Put m >>= k = mkPut $ \t o s -> case m t o s of
    (# s', o', x #) -> unPut (k x) t o' s'
  {-# INLINE (>>=) #-}

instance Semigroup (Put ()) where
  (<>) = (*>)
  {-# INLINE (<>) #-}

instance Monoid (Put ()) where
  mempty = pure ()
  {-# INLINE mempty #-}

-- | The primitive writer: the number of bytes, and the action that writes
-- them at the address given. The action must write that many bytes and no
-- more. It runs only when the bytes are written, not when they are counted.
putWith :: Int -> (Ptr Word8 -> IO ()) -> Put ()
putWith (I# n) write = mkPut $ \t o s -> case t of
  Counting -> (# s, o +# n, () #)
  Buffer start room
    | isTrue# (o +# n ># room) -> (# s, o +# n, () #)
    | otherwise -> case write (Ptr (plusAddr# start o)) of
        IO action -> case action s of
          (# s', () #) -> (# s', o +# n, () #)
{-# INLINE putWith #-}

-- | The number of bytes that the writer writes, counted without writing.
putSize :: Put a -> Int
putSize (Put m) = case runRW# (m Counting 0#) of (# _, n, _ #) -> I# n
{-# INLINE putSize #-}

-- | The bytes that the writer writes. It runs twice, once to count and
-- once to write; 'encode' runs it once for a type that gives its 'byteSize'.
runPut :: Put a -> ByteString
runPut p = runPutSized (putSize p) p
{-# INLINE runPut #-}

-- | 'runPut' as a lazy byte string of one chunk.
runPutLazy :: Put a -> L.ByteString
runPutLazy = L.fromStrict . runPut
{-# INLINE runPutLazy #-}

-- | The bytes of a writer that writes exactly the number of bytes given,
-- in one buffer of that length. A writer that writes more or fewer is an
-- 'error'.
runPutSized :: Int -> Put a -> ByteString
runPutSized len@(I# n) (Put m) = BI.unsafeCreate len $ \(Ptr start) -> IO $ \s ->
  case m (Buffer start n) 0# s of
    (# s', o, _ #)
      | isTrue# (o ==# n) -> (# s', () #)
      | otherwise -> underflow (I# o) len s'
{-# INLINE runPutSized #-}

underflow :: Int -> Int -> State# RealWorld -> (# State# RealWorld, () #)
underflow written len _ =
  error ("Data.Bytewise: a writer wrote " <> show written <> " bytes, not its size " <> show len)
{-# NOINLINE underflow #-}

-- | Write into the memory at the address, which holds the number of bytes
-- given, in one pass. The number of bytes written, or 'Nothing' when they
-- do not fit; the memory may then hold some of them.
putInto :: Put a -> Ptr Word8 -> Int -> IO (Maybe Int)
putInto (Put m) (Ptr start) (I# r) = IO $ \s -> case m (Buffer start r) 0# s of
  (# s', o, _ #)
    | isTrue# (o ># r) -> (# s', Nothing #)
    | otherwise -> (# s', Just (I# o) #)
{-# INLINE putInto #-}

-- | Write the bytes as they are, with no length in front.
putByteString :: ByteString -> Put ()
putByteString (BI.BS fp n) = putWith n $ \to ->
  -- not withForeignPtr (as unsafeUseAsCString is): its keepAlive# takes a
  -- closure for every call
  unsafeWithForeignPtr fp $ \from -> copyBytes to from n
{-# INLINE putByteString #-}

-- | Write the bytes of a short byte string as they are, with no length in
-- front.
putShortByteString :: ShortByteString -> Put ()
putShortByteString bytes = putWith n $ \to -> SBI.copyToPtr bytes 0 to n
  where
    n = SBS.length bytes
{-# INLINE putShortByteString #-}

--------------------------------------------------------------------------------
-- Reading

-- | Why a reader failed, and at which byte of its input.
data Failure
  = -- | The input ended: at the offset, so many bytes were wanted and so
    -- many were left.
    Short {offset :: !Int, wanted :: !Int, left :: !Int}
  | -- | The reader refused the bytes ('fail') at the offset.
    Refused {offset :: !Int, reason :: String}
  deriving (Eq, Show)

-- | The message of a failure, as 'runGet' gives it.
describeFailure :: Failure -> String
describeFailure (Short at n l) =
  "Failed reading: not enough bytes, " <> show n <> " wanted and " <> show l <> " left (at byte " <> show at <> ")"
describeFailure (Refused at why) = "Failed reading: " <> why <> " (at byte " <> show at <> ")"

-- | What a reader gives: the offset after what it read and the value, or
-- why it failed.
type Result a = (# (# Int#, a #) | Failure #)

-- | A reader of bytes. It is given the whole input and the offset to read
-- at. Every value it gives is evaluated, as persist's are: 'pure' and
-- 'fmap' evaluate theirs, so a parse leaves no thunks behind.
--
-- The offset is given in a box, an 'Int', and not as an @Int#@. A reader
-- that GHC knows at the call is called with the bare number all the same.
-- One that it does not know, such as the reader of the elements passed to
-- a loop or a 'get' taken from a dictionary, is called through the generic
-- call of GHC, which is fast for two pointers and slow for a pointer and a
-- number: it then makes a partial application first, and calls that.
newtype Get a = Get {unGet :: ByteString -> Int -> Result a}

-- | A reader from its function: 'mkPut' for readers.
mkGet :: (ByteString -> Int -> Result a) -> Get a
mkGet f = Get (oneShot (\bs -> oneShot (\o -> f bs o)))
{-# INLINE mkGet #-}

instance Functor Get where
  fmap f (Get m) = mkGet $ \bs o -> case m bs o of
    (# (# o', x #) | #) -> let !y = f x in (# (# o', y #) | #)
    (# | e #) -> (# | e #)
  {-# INLINE fmap #-}

instance Applicative Get where
  pure !x = mkGet $ \_ (I# o) -> (# (# o, x #) | #)
  {-# INLINE pure #-}
  Get mf <*> Get mx = mkGet $ \bs o -> case mf bs o of
    (# (# o', f #) | #) -> case mx bs (I# o') of
      (# (# o'', x #) | #) -> let !y = f x in (# (# o'', y #) | #)
      (# | e #) -> (# | e #)
    (# | e #) -> (# | e #)
  {-# INLINE (<*>) #-}
  liftA2 f (Get ma) (Get mb) = mkGet $ \bs o -> case ma bs o of
    (# (# o', a #) | #) -> case mb bs (I# o') of
      (# (# o'', b #) | #) -> let !y = f a b in (# (# o'', y #) | #)
      (# | e #) -> (# | e #)
    (# | e #) -> (# | e #)
  {-# INLINE liftA2 #-}
  Get ma *> Get mb = mkGet $ \bs o -> case ma bs o of
    (# (# o', _ #) | #) -> mb bs (I# o')
    (# | e #) -> (# | e #)
  {-# INLINE (*>) #-}

instance Monad Get where
  Get m >>= k = mkGet $ \bs o -> case m bs o of
    (# (# o', x #) | #) -> unGet (k x) bs (I# o')
    (# | e #) -> (# | e #)
  {-# INLINE (>>=) #-}

instance MonadFail Get where
  fail why = mkGet $ \_ at -> (# | Refused at why #)
  {-# INLINE fail #-}

-- | Read a value from the start of the bytes. Bytes left over after it are
-- not an error.
runGet :: Get a -> ByteString -> Either String a
runGet g bytes = case unGet g bytes 0 of
  (# (# _, x #) | #) -> Right x
  (# | e #) -> Left (describeFailure e)
{-# INLINE runGet #-}

-- | 'runGet' with the failure as a value, to tell an input that ended
-- ('Short') from one that was refused.
runGetFailure :: Get a -> ByteString -> Either Failure a
runGetFailure g bytes = case unGet g bytes 0 of
  (# (# _, x #) | #) -> Right x
  (# | e #) -> Left e
{-# INLINE runGetFailure #-}

-- | The primitive reader: the number of bytes, and the function that reads
-- them from the input at the offset given. The function runs only when the
-- bytes are there, and its result is evaluated before the reader goes on.
getWith :: Int -> (ByteString -> Int -> a) -> Get a
getWith n@(I# n#) f = mkGet $ \bs at@(I# o) ->
  let have = B.length bs - at
   in if
        | n < 0 -> (# | Refused at ("negative length " <> show n) #)
        | n > have -> (# | Short at n have #)
        | otherwise -> let !x = f bs at in (# (# o +# n#, x #) | #)
{-# INLINE getWith #-}

-- | A number of a fixed width at the offset, in the byte order of the host.
peekAt :: (Storable w) => ByteString -> Int -> w
peekAt (BI.BS fp _) at = BI.accursedUnutterablePerformIO (unsafeWithForeignPtr fp (`peekByteOff` at))
{-# INLINE peekAt #-}

-- | The bytes at the offset, as a slice of the input: no copy, and the
-- input stays in memory as long as the slice does.
getBytes :: Int -> Get ByteString
getBytes n = getWith n $ \bs at -> BU.unsafeTake n (BU.unsafeDrop at bs)
{-# INLINE getBytes #-}

-- | The bytes at the offset, copied, so that the input can go.
getByteString :: Int -> Get ByteString
getByteString n = getWith n $ \bs at -> B.copy (BU.unsafeTake n (BU.unsafeDrop at bs))
{-# INLINE getByteString #-}

-- | The bytes at the offset, copied into a short byte string.
getShortByteString :: Int -> Get ShortByteString
getShortByteString n = getWith n $ \bs at -> SBS.toShort (BU.unsafeTake n (BU.unsafeDrop at bs))
{-# INLINE getShortByteString #-}

-- | Pass over the number of bytes given.
skip :: Int -> Get ()
skip n = getWith n (\_ _ -> ())
{-# INLINE skip #-}

-- | The number of bytes left in the input.
remaining :: Get Int
remaining = mkGet $ \bs at@(I# o) -> let !n = B.length bs - at in (# (# o, n #) | #)
{-# INLINE remaining #-}

-- | Whether the input is used up.
isEmpty :: Get Bool
isEmpty = (== 0) <$> remaining
{-# INLINE isEmpty #-}

-- | Fail unless the input is used up.
eof :: Get ()
eof = do
  n <- remaining
  unless (n == 0) $ fail (show n <> " bytes left over")
{-# INLINE eof #-}

-- | Run a reader, and give what it read without moving past it.
lookAhead :: Get a -> Get a
lookAhead (Get m) = mkGet $ \bs at@(I# o) -> case m bs at of
  (# (# _, x #) | #) -> (# (# o, x #) | #)
  (# | e #) -> (# | e #)
{-# INLINE lookAhead #-}

-- | Run a reader; if it fails, give 'Nothing' and stay where it started.
tryGet :: Get a -> Get (Maybe a)
tryGet (Get m) = mkGet $ \bs at@(I# o) -> case m bs at of
  (# (# o', x #) | #) -> (# (# o', Just x #) | #)
  (# | _ #) -> (# (# o, Nothing #) | #)
{-# INLINE tryGet #-}

-- | Run a reader on the next bytes, as many as given, as if the input
-- ended after them. It must read all of them.
isolate :: Int -> Get a -> Get a
isolate n g = do
  start <- mkGet $ \_ at@(I# o) -> (# (# o, at #) | #)
  bytes <- getBytes n
  case runGetFailure (g <* eof) bytes of
    Right x -> pure x
    Left e -> mkGet $ \_ _ -> (# | e {offset = offset e + start} #)
{-# INLINE isolate #-}

--------------------------------------------------------------------------------
-- Numbers of a fixed width

-- | A number written in a fixed number of bytes, in either byte order.
class Fixed a where
  -- | Least significant byte first.
  putLE :: a -> Put ()

  -- | Most significant byte first, the order that sorts as the numbers do.
  putBE :: a -> Put ()

  getLE :: Get a
  getBE :: Get a

-- | A number that 'Serial' writes most significant byte first.
newtype BigEndian a = BigEndian {unBE :: a}
  deriving (Eq, Ord, Show)

-- | A number that 'Serial' writes least significant byte first, as the
-- plain instances do.
newtype LittleEndian a = LittleEndian {unLE :: a}
  deriving (Eq, Ord, Show)

instance (Fixed a) => Serial (BigEndian a) where
  put = putBE . unBE
  {-# INLINE put #-}
  get = BigEndian <$> getBE
  {-# INLINE get #-}

instance (Fixed a) => Serial (LittleEndian a) where
  put = putLE . unLE
  {-# INLINE put #-}
  get = LittleEndian <$> getLE
  {-# INLINE get #-}

hostIsLittle :: Bool
hostIsLittle = Host.targetByteOrder == Host.LittleEndian
{-# INLINE hostIsLittle #-}

-- | Write a word in the byte order asked for (little-endian or not), with
-- the function that swaps its bytes.
putWord :: forall w. (Storable w) => Int -> (w -> w) -> Bool -> w -> Put ()
putWord n swap little w =
  putWith n $ \p -> poke (castPtr p :: Ptr w) (if little == hostIsLittle then w else swap w)
{-# INLINE putWord #-}

-- | Read a word in the byte order asked for.
getWord :: (Storable w) => Int -> (w -> w) -> Bool -> Get w
getWord n swap little = getWith n $ \bs at ->
  let w = peekAt bs at in if little == hostIsLittle then w else swap w
{-# INLINE getWord #-}

instance Fixed Word8 where
  putLE w = putWith 1 (`poke` w)
  {-# INLINE putLE #-}
  putBE = putLE
  {-# INLINE putBE #-}
  getLE = getWith 1 BU.unsafeIndex
  {-# INLINE getLE #-}
  getBE = getLE
  {-# INLINE getBE #-}

instance Fixed Word16 where
  putLE = putWord 2 byteSwap16 True
  {-# INLINE putLE #-}
  putBE = putWord 2 byteSwap16 False
  {-# INLINE putBE #-}
  getLE = getWord 2 byteSwap16 True
  {-# INLINE getLE #-}
  getBE = getWord 2 byteSwap16 False
  {-# INLINE getBE #-}

instance Fixed Word32 where
  putLE = putWord 4 byteSwap32 True
  {-# INLINE putLE #-}
  putBE = putWord 4 byteSwap32 False
  {-# INLINE putBE #-}
  getLE = getWord 4 byteSwap32 True
  {-# INLINE getLE #-}
  getBE = getWord 4 byteSwap32 False
  {-# INLINE getBE #-}

instance Fixed Word64 where
  putLE = putWord 8 byteSwap64 True
  {-# INLINE putLE #-}
  putBE = putWord 8 byteSwap64 False
  {-# INLINE putBE #-}
  getLE = getWord 8 byteSwap64 True
  {-# INLINE getLE #-}
  getBE = getWord 8 byteSwap64 False
  {-# INLINE getBE #-}

-- The other numbers are written as the word of their width: the signed
-- ones in two's complement, 'Int' and 'Word' in 8 bytes, the floating point
-- ones as their IEEE 754 bits.

instance Fixed Int8 where
  putLE = putLE @Word8 . fromIntegral
  {-# INLINE putLE #-}
  putBE = putBE @Word8 . fromIntegral
  {-# INLINE putBE #-}
  getLE = fromIntegral <$> getLE @Word8
  {-# INLINE getLE #-}
  getBE = fromIntegral <$> getBE @Word8
  {-# INLINE getBE #-}

instance Fixed Int16 where
  putLE = putLE @Word16 . fromIntegral
  {-# INLINE putLE #-}
  putBE = putBE @Word16 . fromIntegral
  {-# INLINE putBE #-}
  getLE = fromIntegral <$> getLE @Word16
  {-# INLINE getLE #-}
  getBE = fromIntegral <$> getBE @Word16
  {-# INLINE getBE #-}

instance Fixed Int32 where
  putLE = putLE @Word32 . fromIntegral
  {-# INLINE putLE #-}
  putBE = putBE @Word32 . fromIntegral
  {-# INLINE putBE #-}
  getLE = fromIntegral <$> getLE @Word32
  {-# INLINE getLE #-}
  getBE = fromIntegral <$> getBE @Word32
  {-# INLINE getBE #-}

instance Fixed Int64 where
  putLE = putLE @Word64 . fromIntegral
  {-# INLINE putLE #-}
  putBE = putBE @Word64 . fromIntegral
  {-# INLINE putBE #-}
  getLE = fromIntegral <$> getLE @Word64
  {-# INLINE getLE #-}
  getBE = fromIntegral <$> getBE @Word64
  {-# INLINE getBE #-}

instance Fixed Int where
  putLE = putLE @Word64 . fromIntegral
  {-# INLINE putLE #-}
  putBE = putBE @Word64 . fromIntegral
  {-# INLINE putBE #-}
  getLE = fromIntegral <$> getLE @Word64
  {-# INLINE getLE #-}
  getBE = fromIntegral <$> getBE @Word64
  {-# INLINE getBE #-}

instance Fixed Word where
  putLE = putLE @Word64 . fromIntegral
  {-# INLINE putLE #-}
  putBE = putBE @Word64 . fromIntegral
  {-# INLINE putBE #-}
  getLE = fromIntegral <$> getLE @Word64
  {-# INLINE getLE #-}
  getBE = fromIntegral <$> getBE @Word64
  {-# INLINE getBE #-}

instance Fixed Float where
  putLE = putLE . castFloatToWord32
  {-# INLINE putLE #-}
  putBE = putBE . castFloatToWord32
  {-# INLINE putBE #-}
  getLE = castWord32ToFloat <$> getLE
  {-# INLINE getLE #-}
  getBE = castWord32ToFloat <$> getBE
  {-# INLINE getBE #-}

instance Fixed Double where
  putLE = putLE . castDoubleToWord64
  {-# INLINE putLE #-}
  putBE = putBE . castDoubleToWord64
  {-# INLINE putBE #-}
  getLE = castWord64ToDouble <$> getLE
  {-# INLINE getLE #-}
  getBE = castWord64ToDouble <$> getBE
  {-# INLINE getBE #-}

--------------------------------------------------------------------------------
-- The instances of base and bytestring

-- The numbers are little-endian.

instance Serial Word8 where
  put = putLE
  {-# INLINE put #-}
  get = getLE
  {-# INLINE get #-}
  byteSize _ = 1
  {-# INLINE byteSize #-}

instance Serial Word16 where
  put = putLE
  {-# INLINE put #-}
  get = getLE
  {-# INLINE get #-}
  byteSize _ = 2
  {-# INLINE byteSize #-}

instance Serial Word32 where
  put = putLE
  {-# INLINE put #-}
  get = getLE
  {-# INLINE get #-}
  byteSize _ = 4
  {-# INLINE byteSize #-}

instance Serial Word64 where
  put = putLE
  {-# INLINE put #-}
  get = getLE
  {-# INLINE get #-}
  byteSize _ = 8
  {-# INLINE byteSize #-}

instance Serial Word where
  put = putLE
  {-# INLINE put #-}
  get = getLE
  {-# INLINE get #-}
  byteSize _ = 8
  {-# INLINE byteSize #-}

instance Serial Int8 where
  put = putLE
  {-# INLINE put #-}
  get = getLE
  {-# INLINE get #-}
  byteSize _ = 1
  {-# INLINE byteSize #-}

instance Serial Int16 where
  put = putLE
  {-# INLINE put #-}
  get = getLE
  {-# INLINE get #-}
  byteSize _ = 2
  {-# INLINE byteSize #-}

instance Serial Int32 where
  put = putLE
  {-# INLINE put #-}
  get = getLE
  {-# INLINE get #-}
  byteSize _ = 4
  {-# INLINE byteSize #-}

instance Serial Int64 where
  put = putLE
  {-# INLINE put #-}
  get = getLE
  {-# INLINE get #-}
  byteSize _ = 8
  {-# INLINE byteSize #-}

instance Serial Int where
  put = putLE
  {-# INLINE put #-}
  get = getLE
  {-# INLINE get #-}
  byteSize _ = 8
  {-# INLINE byteSize #-}

instance Serial Float where
  put = putLE
  {-# INLINE put #-}
  get = getLE
  {-# INLINE get #-}
  byteSize _ = 4
  {-# INLINE byteSize #-}

instance Serial Double where
  put = putLE
  {-# INLINE put #-}
  get = getLE
  {-# INLINE get #-}
  byteSize _ = 8
  {-# INLINE byteSize #-}

instance Serial () where
  put () = pure ()
  {-# INLINE put #-}
  get = pure ()
  {-# INLINE get #-}
  byteSize _ = 0
  {-# INLINE byteSize #-}

-- | The number of a constructor, in one byte, at most the one given.
getTag :: Word8 -> Get Word8
getTag most = do
  tag <- getLE
  when (tag > most) $ fail ("constructor number " <> show tag <> " is not one")
  pure tag
{-# INLINE getTag #-}

-- | 'False' is the byte 0, 'True' the byte 1.
instance Serial Bool where
  put b = putLE @Word8 (if b then 1 else 0)
  {-# INLINE put #-}
  get = (== 1) <$> getTag 1
  {-# INLINE get #-}
  byteSize _ = 1
  {-# INLINE byteSize #-}

-- | 'LT' is the byte 0, 'EQ' 1, 'GT' 2.
instance Serial Ordering where
  put o = putLE @Word8 (fromIntegral (fromEnum o))
  {-# INLINE put #-}
  get = toEnum . fromIntegral <$> getTag 2
  {-# INLINE get #-}
  byteSize _ = 1
  {-# INLINE byteSize #-}

-- | 'Nothing' is the byte 0; 'Just' is the byte 1 and the value.
instance (Serial a) => Serial (Maybe a) where
  put = putMaybeOf put
  {-# INLINE put #-}
  get = getMaybeOf get
  {-# INLINE get #-}
  byteSize Nothing = 1
  byteSize (Just x) = 1 + byteSize x
  {-# INLINE byteSize #-}

-- | An optional value, its content written with the writer given: the byte 0
-- for 'Nothing', the byte 1 and the content for 'Just'.
putMaybeOf :: (a -> Put ()) -> Maybe a -> Put ()
putMaybeOf _ Nothing = putLE @Word8 0
putMaybeOf content (Just x) = putLE @Word8 1 *> content x
{-# INLINE putMaybeOf #-}

-- | Read what 'putMaybeOf' wrote, the content with the reader given. A first
-- byte other than 0 and 1 is refused.
getMaybeOf :: Get a -> Get (Maybe a)
getMaybeOf content =
  getTag 1 >>= \case
    0 -> pure Nothing
    _ -> Just <$> content
{-# INLINE getMaybeOf #-}

-- | 'Left' is the byte 0 and its value, 'Right' the byte 1 and its value.
instance (Serial a, Serial b) => Serial (Either a b) where
  put (Left x) = putLE @Word8 0 *> put x
  put (Right y) = putLE @Word8 1 *> put y
  {-# INLINE put #-}
  get =
    getTag 1 >>= \case
      0 -> Left <$> get
      _ -> Right <$> get
  {-# INLINE get #-}
  byteSize (Left x) = 1 + byteSize x
  byteSize (Right y) = 1 + byteSize y
  {-# INLINE byteSize #-}

-- The tuples are their elements, one after the other.

instance (Serial a, Serial b) => Serial (a, b) where
  put (a, b) = put a *> put b
  {-# INLINE put #-}
  get = (,) <$> get <*> get
  {-# INLINE get #-}
  byteSize (a, b) = byteSize a + byteSize b
  {-# INLINE byteSize #-}

instance (Serial a, Serial b, Serial c) => Serial (a, b, c) where
  put (a, b, c) = put a *> put b *> put c
  {-# INLINE put #-}
  get = (,,) <$> get <*> get <*> get
  {-# INLINE get #-}
  byteSize (a, b, c) = byteSize a + byteSize b + byteSize c
  {-# INLINE byteSize #-}

instance (Serial a, Serial b, Serial c, Serial d) => Serial (a, b, c, d) where
  put (a, b, c, d) = put a *> put b *> put c *> put d
  {-# INLINE put #-}
  get = (,,,) <$> get <*> get <*> get <*> get
  {-# INLINE get #-}
  byteSize (a, b, c, d) = byteSize a + byteSize b + byteSize c + byteSize d
  {-# INLINE byteSize #-}

instance (Serial a, Serial b, Serial c, Serial d, Serial e) => Serial (a, b, c, d, e) where
  put (a, b, c, d, e) = put a *> put b *> put c *> put d *> put e
  {-# INLINE put #-}
  get = (,,,,) <$> get <*> get <*> get <*> get <*> get
  {-# INLINE get #-}
  byteSize (a, b, c, d, e) = byteSize a + byteSize b + byteSize c + byteSize d + byteSize e
  {-# INLINE byteSize #-}

-- | A list is its length in 8 bytes, little-endian, then its elements.
instance (Serial a) => Serial [a] where
  put xs = putLE @Word64 (fromIntegral (length xs)) *> putListOf put xs
  {-# INLINE put #-}
  get = getLE @Word64 >>= \count -> getCounted count get
  {-# INLINE get #-}
  byteSize xs = 8 + sum (map byteSize xs)
  {-# INLINE byteSize #-}

-- | The values of a list, each written with the writer given, in their
-- order and with no count in front: the caller writes the count, in the width
-- and byte order it wants, or none where the reader knows it.
--
-- > putBE @Word32 (fromIntegral (length xs)) *> putListOf putBE xs
putListOf :: (a -> Put ()) -> [a] -> Put ()
putListOf = mapM_
{-# INLINE putListOf #-}

-- | So many values, each read with the reader given, in their order: a
-- list with no count in front. A number below one reads nothing.
--
-- The loop is copied to where it is used, so there it calls the reader of
-- the values directly when GHC knows it.
getListOf :: Int -> Get a -> Get [a]
getListOf n = getCounted (fromIntegral (max 0 n))
{-# INLINE getListOf #-}

-- | 'getListOf', with the count as a list has it in front. Each value is
-- evaluated as it is read.
getCounted :: Word64 -> Get a -> Get [a]
getCounted count element = go [] count
  where
    go acc 0 = pure (reverse acc)
    go acc n = do
      !x <- element
      go (x : acc) (n - 1)
{-# INLINE getCounted #-}

-- | A non-empty list is written as a list; an empty one is refused.
instance (Serial a) => Serial (NonEmpty a) where
  put (x :| xs) = put (x : xs)
  {-# INLINE put #-}
  get =
    get >>= \case
      x : xs -> pure (x :| xs)
      [] -> fail "an empty list, where one that is not empty was wanted"
  {-# INLINE get #-}
  byteSize (x :| xs) = byteSize (x : xs)
  {-# INLINE byteSize #-}

-- | Bytes are their length in 8 bytes, little-endian, then the bytes. They
-- are read as a copy.
instance Serial ByteString where
  put bytes = putLE (B.length bytes) *> putByteString bytes
  {-# INLINE put #-}
  get = getLE >>= getByteString
  {-# INLINE get #-}
  byteSize bytes = 8 + B.length bytes
  {-# INLINE byteSize #-}

instance Serial L.ByteString where
  put bytes = putLE (L.length bytes) *> mapM_ putByteString (L.toChunks bytes)
  {-# INLINE put #-}
  get = L.fromStrict <$> get
  {-# INLINE get #-}
  byteSize bytes = 8 + fromIntegral (L.length bytes)
  {-# INLINE byteSize #-}

instance Serial ShortByteString where
  put bytes = putLE (SBS.length bytes) *> putShortByteString bytes
  {-# INLINE put #-}
  get = getLE >>= getShortByteString
  {-# INLINE get #-}
  byteSize bytes = 8 + SBS.length bytes
  {-# INLINE byteSize #-}

-- | A character is its UTF-8 bytes.
instance Serial Char where
  put c
    | n <= 0x7f = byte n
    | n <= 0x7ff = byte (0xc0 .|. shiftR n 6) *> follower 0
    | n <= 0xffff = byte (0xe0 .|. shiftR n 12) *> follower 6 *> follower 0
    | otherwise = byte (0xf0 .|. shiftR n 18) *> follower 12 *> follower 6 *> follower 0
    where
      n = ord c
      byte = putLE @Word8 . fromIntegral
      follower k = byte (0x80 .|. (shiftR n k .&. 0x3f))
  get = do
    w <- fromIntegral <$> getLE @Word8
    code <-
      if
        | w < 0x80 -> pure w
        | w < 0xe0 -> followers (w .&. 0x1f) 1
        | w < 0xf0 -> followers (w .&. 0x0f) 2
        | otherwise -> followers (w .&. 0x07) 3
    when (code > 0x10ffff) $ fail "Invalid character"
    pure (chr code)
    where
      followers :: Int -> Int -> Get Int
      followers acc 0 = pure acc
      followers acc k = do
        b <- getLE @Word8
        followers (shiftL acc 6 .|. (fromIntegral b .&. 0x3f)) (k - 1)
  byteSize c
    | n <= 0x7f = 1
    | n <= 0x7ff = 2
    | n <= 0xffff = 3
    | otherwise = 4
    where
      n = ord c

-- | A natural number is the list of its bytes, least significant first.
instance Serial Natural where
  put = put . bytesOf
  get = fromBytes <$> get

-- | An integer is whether it is negative, then the bytes of its absolute
-- value as a natural number.
instance Serial Integer where
  put n = put (n < 0) *> put (bytesOf (abs n))
  get = do
    negative <- get
    magnitude <- fromBytes <$> get
    pure (if negative then negate magnitude else magnitude)

-- | The bytes of a number that is not negative, least significant first,
-- and none for zero.
bytesOf :: (Integral a) => a -> [Word8]
bytesOf 0 = []
bytesOf n = fromIntegral (n `mod` 256) : bytesOf (n `div` 256)

fromBytes :: (Num a) => [Word8] -> a
fromBytes = foldr (\b acc -> acc * 256 + fromIntegral b) 0
