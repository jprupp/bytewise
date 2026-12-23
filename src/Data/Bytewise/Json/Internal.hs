{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnboxedTuples #-}
{-# OPTIONS_HADDOCK hide #-}

-- |
-- Module      : Data.Bytewise.Json.Internal
-- Description : The value, the writer and the reader of JSON
--
-- Nothing here is part of the interface: import "Data.Bytewise.Json".
module Data.Bytewise.Json.Internal
  ( -- * Values
    Value (..),
    Number (..),
    Object,
    Array,
    Key,

    -- * Objects
    objectEmpty,
    objectFromList,
    objectToList,
    objectLookup,
    objectSize,

    -- * Numbers
    normalize,
    fromDouble,
    toRealFloatNumber,
    integerOf,
    isWhole,

    -- * Writing
    Encoding,
    toLazyBytes,
    toStrictBytes,
    fromBuilder,
    toBuilder,
    rawBytes,
    hexEnc,
    hexReversedEnc,
    byte,
    intEnc,
    wordEnc,
    integerEnc,
    numberEnc,
    doubleEnc,
    floatEnc,
    textEnc,
    keyEnc,
    commaKeyEnc,
    listEnc,
    valueEnc,

    -- * Reading
    readValue,
  )
where

import Control.DeepSeq (NFData (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Builder.Extra (BufferWriter, Next (..), runBuilder)
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Lazy qualified as L
import Data.ByteString.Lazy.Internal qualified as LI
import Data.ByteString.Short.Internal (ShortByteString (SBS))
import Data.List (sortBy)
import Data.Ratio (denominator, numerator, (%))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Array qualified as TA
import Data.Text.Internal (Text (Text))
import Data.Text.Internal.Validate (isValidUtf8ByteString)
import Foreign.Marshal.Utils (copyBytes)
import GHC.ByteOrder qualified as Host
import GHC.Exts
import GHC.Float (floatToDigits)
import GHC.ForeignPtr (ForeignPtr (ForeignPtr), ForeignPtrContents (FinalPtr), mallocPlainForeignPtrBytes, unsafeWithForeignPtr)
import GHC.IO (IO (IO), unsafeDupablePerformIO)
import GHC.Num.Integer (Integer (IS))
import GHC.Word (Word8)

--------------------------------------------------------------------------------
-- Values

-- | The name of a field.
type Key = Text

-- | The items of an array.
type Array = [Value]

-- | A JSON value. It is evaluated to its leaves when it was read from bytes.
data Value
  = Object !Object
  | Array Array
  | String {-# UNPACK #-} !Text
  | Number {-# UNPACK #-} !Number
  | Bool !Bool
  | Null
  deriving (Eq, Ord, Show)

instance NFData Value where
  rnf (Object o) = rnf o
  rnf (Array xs) = rnf xs
  rnf _ = ()

instance IsString Value where
  fromString = String . T.pack

-- | An exact decimal: a whole number times a power of ten. The power is never
-- computed out unless a function says so: @1e1000000000@ is a small value.
data Number = Decimal
  { coefficient :: !Integer,
    base10Exponent :: !Int
  }

instance NFData Number where
  rnf !_ = ()

instance Eq Number where
  a == b
    | base10Exponent a == base10Exponent b = coefficient a == coefficient b
    | otherwise = coefficient a' == coefficient b' && base10Exponent a' == base10Exponent b'
    where
      a' = normalize a
      b' = normalize b

instance Ord Number where
  compare a b
    | base10Exponent a == base10Exponent b = compare (coefficient a) (coefficient b)
    | signum (coefficient a) /= signum (coefficient b) = compare (signum (coefficient a)) (signum (coefficient b))
    | coefficient a == 0 = EQ
    | otherwise = case compare (magnitude a) (magnitude b) of
        -- of one magnitude, so the exponents are as near as the digits are many
        EQ -> let e = min (base10Exponent a) (base10Exponent b) in compare (at e a) (at e b)
        o -> if coefficient a > 0 then o else compare EQ o
    where
      magnitude (Decimal c e) = toInteger (decimalDigits c) + toInteger e
      at e (Decimal c x) = c * 10 ^ (x - e)

instance Show Number where
  showsPrec p n
    | coefficient n < 0 = showParen (p > 6) (showString text)
    | otherwise = showString text
    where
      text = map (toEnum . fromEnum) (B.unpack (toStrictBytes (showEnc n)))
      showEnc (Decimal c e) = decimalPoint (c < 0) (normalize (Decimal (abs c) e))

-- | A sum of numbers whose exponents are far apart is as long as their
-- distance: do not add numbers of a stranger. A product is always small.
instance Num Number where
  Decimal a x + Decimal b y
    | x == y = Decimal (a + b) x
    | x > y = Decimal (a * 10 ^ (x - y) + b) y
    | otherwise = Decimal (a + b * 10 ^ (y - x)) x
  Decimal a x * Decimal b y = Decimal (a * b) (x + y)
  negate (Decimal a x) = Decimal (negate a) x
  abs (Decimal a x) = Decimal (abs a) x
  signum (Decimal a _) = Decimal (signum a) 0
  fromInteger i = Decimal i 0

-- | Only for numbers with a finite decimal form, as literals have; any other
-- is an 'error'.
instance Fractional Number where
  recip n = fromRational (recip (toRational' n))
    where
      toRational' (Decimal c e) = if e >= 0 then fromInteger (c * 10 ^ e) else c % (10 ^ negate e)
  fromRational r = case powers (denominator r) 0 0 of
    Just k -> Decimal (numerator r * (10 ^ k `quot` denominator r)) (negate k)
    Nothing -> error "Data.Bytewise.Json: a number without a finite decimal form"
    where
      powers :: Integer -> Int -> Int -> Maybe Int
      powers d a b
        | d == 1 = Just (max a b)
        | even d = powers (d `quot` 2) (a + 1) b
        | d `rem` 5 == 0 = powers (d `quot` 5) a (b + 1)
        | otherwise = Nothing

-- | Without zeros at the end of the coefficient.
normalize :: Number -> Number
normalize (Decimal 0 _) = Decimal 0 0
normalize n@(Decimal c0 e0)
  | IS i <- c0 = small (I# i) e0
  | c0 `rem` 10 /= 0 = n
  | otherwise = go c0 e0
  where
    small !c !e = case c `quotRem` 10 of
      (q, 0) -> small q (e + 1)
      _ -> Decimal (toInteger c) e
    go !c !e = case c `quotRem` 10 of
      (q, 0) -> go q (e + 1)
      _ -> Decimal c e

fromDouble :: (RealFloat a) => a -> Number
fromDouble d
  | d == 0 = Decimal 0 0
  | d < 0 = negate (fromDouble (negate d))
  | otherwise = case floatToDigits 10 d of
      (ds, e) -> Decimal (foldl (\a x -> a * 10 + toInteger x) 0 ds) (e - length ds)
{-# SPECIALIZE fromDouble :: Double -> Number #-}

-- | The nearest floating number.
toRealFloatNumber :: (RealFloat a) => Number -> a
toRealFloatNumber (Decimal c e)
  | c == 0 = 0
  | floatDigits result == 53, abs c <= 9007199254740992, e >= -22, e <= 22 = if e < 0 then fromInteger c / 10 ^ negate e else fromInteger c * 10 ^ e
  | m > 400 = if c < 0 then -1 / 0 else 1 / 0
  | m < -400 = 0
  | e >= 0 = fromInteger (c * 10 ^ e)
  | otherwise = result
  where
    result = fromRational (c % 10 ^ negate e)
    m = toInteger (decimalDigits c) + toInteger e
{-# SPECIALIZE toRealFloatNumber :: Number -> Double #-}

decimalDigits :: Integer -> Int
decimalDigits = length . show . abs

-- | Whether it is a whole number; nothing large is computed.
isWhole :: Number -> Bool
isWhole (Decimal c e) = e >= 0 || c == 0 || base10Exponent (normalize (Decimal c e)) >= 0

-- | The whole number, if it is one and its exponent is at most the limit.
integerOf :: Int -> Number -> Maybe Integer
integerOf limit n@(Decimal c e)
  | e == 0 = Just c
  | c == 0 = Just 0
  | e > 0 = if e <= limit then Just (c * 10 ^ e) else Nothing
  | Decimal c' e' <- normalize n, e' >= 0, e' <= limit = Just (c' * 10 ^ e')
  | otherwise = Nothing
{-# INLINE integerOf #-}

--------------------------------------------------------------------------------
-- Objects

-- | The fields of an object, in the order of their names, each name once.
data Object = Obj (SmallArray# Text) (SmallArray# Value)

data Fields = NoField | Field {-# UNPACK #-} !Text Value Fields

instance Eq Object where
  a == b = objectSize a == objectSize b && objectToList a == objectToList b

instance Ord Object where
  compare a b = compare (objectToList a) (objectToList b)

instance Show Object where
  showsPrec p o = showParen (p > 10) (showString "fromList " . shows (objectToList o))

instance NFData Object where
  rnf o = rnf (objectToList o)

-- | Of two equal names the later one counts.
instance IsList Object where
  type Item Object = (Text, Value)
  fromList = objectFromList
  toList = objectToList

instance Semigroup Object where
  a <> b
    | objectSize a == 0 = b
    | objectSize b == 0 = a
    | otherwise = objectFromList (objectToList b ++ objectToList a)

instance Monoid Object where
  mempty = objectEmpty

objectEmpty :: Object
objectEmpty = fromFields 0# NoField

objectSize :: Object -> Int
objectSize (Obj ks _) = I# (sizeofSmallArray# ks)
{-# INLINE objectSize #-}

-- | Of two equal names the later one counts.
objectFromList :: [(Text, Value)] -> Object
objectFromList xs = go 0# NoField (reverse xs)
  where
    go n acc [] = fromFields n acc
    go n acc ((k, v) : r) = go (n +# 1#) (Field k v acc) r

objectToList :: Object -> [(Text, Value)]
objectToList (Obj ks vs) = go 0#
  where
    n = sizeofSmallArray# ks
    go i
      | isTrue# (i >=# n) = []
      | (# k #) <- indexSmallArray# ks i, (# v #) <- indexSmallArray# vs i = (k, v) : go (i +# 1#)

objectLookup :: Text -> Object -> Maybe Value
objectLookup key (Obj ks vs)
  | isTrue# (n <=# 16#) = scan 0#
  | otherwise = search 0# n
  where
    n = sizeofSmallArray# ks
    at i = case indexSmallArray# vs i of (# v #) -> Just v
    scan i
      | isTrue# (i >=# n) = Nothing
      | (# k #) <- indexSmallArray# ks i = if sameText k key then at i else scan (i +# 1#)
    search lo hi
      | isTrue# (lo >=# hi) = Nothing
      | otherwise =
          let mid = uncheckedIShiftRL# (lo +# hi) 1#
           in case indexSmallArray# ks mid of
                (# k #) -> case compareText key k of
                  LT -> search lo mid
                  EQ -> at mid
                  GT -> search (mid +# 1#) hi

sameText :: Text -> Text -> Bool
sameText (Text (TA.ByteArray a) (I# i) (I# n)) (Text (TA.ByteArray b) (I# j) (I# m)) =
  isTrue# (n ==# m) && isTrue# (compareByteArrays# a i b j n ==# 0#)
{-# INLINE sameText #-}

compareText :: Text -> Text -> Ordering
compareText (Text (TA.ByteArray a) (I# i) (I# n)) (Text (TA.ByteArray b) (I# j) (I# m)) =
  case compareByteArrays# a i b j (if isTrue# (n <# m) then n else m) of
    0# -> compare (I# n) (I# m)
    o -> if isTrue# (o <# 0#) then LT else GT
{-# INLINE compareText #-}

-- | The object of fields given with the last one first, and their count. Of two
-- equal names the one that is nearer to the end of the list counts, the
-- first of a document.
fromFields :: Int# -> Fields -> Object
fromFields n fields
  | isTrue# (n ># 24#) = many (sortBy (\(a, _) (b, _) -> compareText a b) (inOrder [] fields))
  | otherwise = case runRW# few of (# _, o #) -> o
  where
    inOrder acc NoField = acc
    inOrder acc (Field k v r) = inOrder ((k, v) : acc) r
    -- the sort is stable: the first of equal names comes first
    many xs = case distinct xs of
      ys -> case length ys of
        I# m -> case runRW# (fill m ys) of (# _, o #) -> o
    distinct (a : b : r)
      | sameText (fst a) (fst b) = distinct (a : r)
      | otherwise = a : distinct (b : r)
    distinct xs = xs
    fill m ys s0 = case newSmallArray# m T.empty s0 of
      (# s1, ks #) -> case newSmallArray# m Null s1 of
        (# s2, vs #) ->
          let go _ [] s = s
              go i ((k, v) : r) s = go (i +# 1#) r (writeSmallArray# vs i v (writeSmallArray# ks i k s))
           in freeze ks vs (go 0# ys s2)
    freeze ks vs s0 = case unsafeFreezeSmallArray# ks s0 of
      (# s1, ks' #) -> case unsafeFreezeSmallArray# vs s1 of
        (# s2, vs' #) -> (# s2, Obj ks' vs' #)
    -- the sorted fields lie at the end of the arrays, from i; each new one is
    -- put in its place, which is the first when the document is in order
    few s0 = case newSmallArray# n T.empty s0 of
      (# s1, ks #) -> case newSmallArray# n Null s1 of
        (# s2, vs #) ->
          let insert i NoField s
                | isTrue# (i ==# 0#) = freeze ks vs s
                | otherwise = case freezeSmallArray# ks i (n -# i) s of
                    (# s3, ks' #) -> case freezeSmallArray# vs i (n -# i) s3 of
                      (# s4, vs' #) -> (# s4, Obj ks' vs' #)
              insert i (Field k v r) s = place i i k v r s
              place i j k v r s
                | isTrue# (j >=# n) = put i j k v r s
                | otherwise = case readSmallArray# ks j s of
                    (# s3, k' #) -> case compareText k k' of
                      LT -> put i j k v r s3
                      EQ -> insert i r (writeSmallArray# vs j v s3)
                      GT -> place i (j +# 1#) k v r s3
              put i j k v r s = case shift i j s of
                s3 -> insert (i -# 1#) r (writeSmallArray# vs (j -# 1#) v (writeSmallArray# ks (j -# 1#) k s3))
              shift i j s
                | isTrue# (i >=# j) = s
                | otherwise = case readSmallArray# ks i s of
                    (# s3, k #) -> case readSmallArray# vs i s3 of
                      (# s4, v #) -> shift (i +# 1#) j (writeSmallArray# vs (i -# 1#) v (writeSmallArray# ks (i -# 1#) k s4))
           in insert n fields s2

--------------------------------------------------------------------------------
-- The writer

-- | JSON that is written: a function that puts its bytes in the buffer at an
-- address, given the end of the buffer, and returns where it stopped. A full
-- buffer is set aside and the next one is larger.
newtype Encoding = Encoding (MutVar# RealWorld Sink -> Addr# -> Addr# -> State# RealWorld -> (# State# RealWorld, Addr#, Addr# #))

-- | The buffer that is being filled, its length, and the full ones, the last
-- first.
data Sink = Sink Addr# ForeignPtrContents Int# [ByteString]

instance Semigroup Encoding where
  Encoding f <> Encoding g = Encoding (\v p e s -> case f v p e s of (# s', p', e' #) -> g v p' e' s')
  {-# INLINE (<>) #-}

instance Monoid Encoding where
  mempty = Encoding (\_ p e s -> (# s, p, e #))
  {-# INLINE mempty #-}

instance Show Encoding where
  show = show . toLazyBytes

instance Eq Encoding where
  a == b = toLazyBytes a == toLazyBytes b

instance Ord Encoding where
  compare a b = compare (toLazyBytes a) (toLazyBytes b)

instance NFData Encoding where
  rnf !_ = ()

-- | At most so many bytes: the room is checked once, and the writer must keep
-- to it.
bounded :: Int# -> (Addr# -> State# RealWorld -> (# State# RealWorld, Addr# #)) -> Encoding
bounded n f = Encoding $ \v p e s ->
  if isTrue# (minusAddr# e p >=# n)
    then case f p s of (# s', p' #) -> (# s', p', e #)
    else case grow v p n s of
      (# s1, p1, e1 #) -> case f p1 s1 of (# s2, p2 #) -> (# s2, p2, e1 #)
{-# INLINE bounded #-}

-- | Set the buffer aside, and take a new one with room for so many bytes.
grow :: MutVar# RealWorld Sink -> Addr# -> Int# -> State# RealWorld -> (# State# RealWorld, Addr#, Addr# #)
grow v p n s0 = case readMutVar# v s0 of
  (# s1, Sink a c size full #) ->
    let !used = I# (minusAddr# p a)
        !new = max (I# n) (min 32000 (4 * I# size))
        IO alloc = mallocPlainForeignPtrBytes new :: IO (ForeignPtr Word8)
        !full' = if used == 0 then full else BI.BS (ForeignPtr a c) used : full
     in case alloc s1 of
          (# s2, ForeignPtr a' c' #) -> case new of
            I# new' -> case writeMutVar# v (Sink a' c' new' full') s2 of
              s3 -> (# s3, a', plusAddr# a' new' #)
{-# NOINLINE grow #-}

-- | The buffers of an encoding, in order.
chunks :: Encoding -> [ByteString]
chunks (Encoding f) = unsafeDupablePerformIO $ do
  ForeignPtr a c <- mallocPlainForeignPtrBytes 1000 :: IO (ForeignPtr Word8)
  IO $ \s0 -> case newMutVar# (Sink a c 1000# []) s0 of
    (# s1, v #) -> case f v a (plusAddr# a 1000#) s1 of
      (# s2, p, _ #) -> case readMutVar# v s2 of
        (# s3, Sink b d size full #) ->
          let !used = I# (minusAddr# p b)
              !piece = BI.BS (ForeignPtr b d) used
              -- a buffer that is mostly empty is not kept
              !kept = if 2 * used < I# size then B.copy piece else piece
           in (# s3, if used == 0 then reverse full else reverse (kept : full) #)

toLazyBytes :: Encoding -> L.ByteString
toLazyBytes = foldr LI.Chunk LI.Empty . chunks

toStrictBytes :: Encoding -> ByteString
toStrictBytes x = case chunks x of
  [one] -> one
  many -> B.concat many

-- | The writer as a builder of @bytestring@.
toBuilder :: Encoding -> Builder
toBuilder x = BB.lazyByteString (toLazyBytes x)

-- | The bytes of a builder, which must be JSON.
fromBuilder :: Builder -> Encoding
fromBuilder b = Encoding (\v p e s -> feed (runBuilder b) v p e s)

feed :: BufferWriter -> MutVar# RealWorld Sink -> Addr# -> Addr# -> State# RealWorld -> (# State# RealWorld, Addr#, Addr# #)
feed w v p e s0 = case w (Ptr p) (I# (minusAddr# e p)) of
  IO run -> case run s0 of
    (# s1, (I# n, next) #) ->
      let p1 = plusAddr# p n
       in case next of
            Done -> (# s1, p1, e #)
            More (I# m) w' -> case grow v p1 m s1 of (# s2, p2, e2 #) -> feed w' v p2 e2 s2
            Chunk c w' -> case rawBytes c of
              Encoding g -> case g v p1 e s1 of (# s2, p2, e2 #) -> feed w' v p2 e2 s2

-- | Bytes as they are, which must be JSON.
rawBytes :: ByteString -> Encoding
rawBytes (BI.BS fp n@(I# n')) = bounded n' $ \p s ->
  case unsafeWithForeignPtr fp (\q -> copyBytes (Ptr p) q n) of
    IO copy -> case copy s of (# s', _ #) -> (# s', plusAddr# p n' #)

-- | Bytes in hex, in lowercase and between quotes.
hexEnc :: ByteString -> Encoding
hexEnc (BI.BS fp (I# n)) = bounded (2# *# n +# 2#) $ \p s ->
  case unsafeWithForeignPtr fp (\(Ptr q) -> IO (\z -> (# fill (plusAddr# p 1#) q 0# (put8 p '"'# z), () #))) of
    IO run -> case run s of
      (# s1, _ #) -> let end = plusAddr# p (2# *# n +# 1#) in (# put8 end '"'# s1, plusAddr# end 1# #)
  where
    fill o q i z
      | isTrue# (i +# 4# <=# n) = case one 0# z of z1 -> case one 1# z1 of z2 -> case one 2# z2 of z3 -> case one 3# z3 of z4 -> fill o q (i +# 4#) z4
      | isTrue# (i <# n) = fill o q (i +# 1#) (one 0# z)
      | otherwise = z
      where
        one k = \y -> case readWord8OffAddr# (plusAddr# q i) k y of
          (# y1, w #) -> writeWord16OffAddr# (plusAddr# o (2# *# i)) k (hexPair w) y1
        {-# INLINE one #-}

-- | Bytes in hex, the last byte first, in lowercase and between quotes: how
-- Bitcoin shows a hash.
hexReversedEnc :: ShortByteString -> Encoding
hexReversedEnc (SBS a) = bounded (2# *# n +# 2#) $ \p s ->
  let end = plusAddr# p (2# *# n +# 1#)
      fill i o z
        | isTrue# (i >=# 0#) = fill (i -# 1#) (plusAddr# o 2#) (writeWord16OffAddr# o 0# (hexPair (indexWord8Array# a i)) z)
        | otherwise = z
   in (# put8 end '"'# (fill (n -# 1#) (plusAddr# p 1#) (put8 p '"'# s)), plusAddr# end 1# #)
  where
    n = sizeofByteArray# a

-- | The two hex digits of a byte, as they lie in memory.
hexPair :: Word8# -> Word16#
hexPair w = indexWord16OffAddr# "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebfc0c1c2c3c4c5c6c7c8c9cacbcccdcecfd0d1d2d3d4d5d6d7d8d9dadbdcdddedfe0e1e2e3e4e5e6e7e8e9eaebecedeeeff0f1f2f3f4f5f6f7f8f9fafbfcfdfeff"# (word2Int# (word8ToWord# w))
{-# INLINE hexPair #-}

put8 :: Addr# -> Char# -> State# RealWorld -> State# RealWorld
put8 p c = writeCharOffAddr# p 0# c
{-# INLINE put8 #-}

-- | One ASCII character.
byte :: Char -> Encoding
byte (C# c) = bounded 1# (\p s -> (# put8 p c s, plusAddr# p 1# #))
{-# INLINE byte #-}

--------------------------------------------------------------------------------
-- Writing numbers

-- | A digit of the table of the numbers from 00 to 99.
pairDigit :: Int# -> Char#
pairDigit i = indexCharOffAddr# "00010203040506070809101112131415161718192021222324252627282930313233343536373839404142434445464748495051525354555657585960616263646566676869707172737475767778798081828384858687888990919293949596979899"# i
{-# INLINE pairDigit #-}

countDigits :: Word# -> Int#
countDigits w0 = go w0 1#
  where
    go w n
      | isTrue# (ltWord# w 10##) = n
      | isTrue# (ltWord# w 100##) = n +# 1#
      | isTrue# (ltWord# w 1000##) = n +# 2#
      | isTrue# (ltWord# w 10000##) = n +# 3#
      | otherwise = go (quotWord# w 10000##) (n +# 4#)

-- | The digits of a number, with zeros before it, in a field of so many bytes.
putDigits :: Int# -> Word# -> Addr# -> State# RealWorld -> State# RealWorld
putDigits n w p s
  | isTrue# (n >=# 2#) = case quotRemWord# w 100## of
      (# q, r #) ->
        let i = 2# *# word2Int# r
            at = n -# 2#
         in putDigits at q p (writeCharOffAddr# p (at +# 1#) (pairDigit (i +# 1#)) (writeCharOffAddr# p at (pairDigit i) s))
  | isTrue# (n ==# 1#) = put8 p (chr# (48# +# word2Int# (remWord# w 10##))) s
  | otherwise = s

putWord :: Word# -> Addr# -> State# RealWorld -> (# State# RealWorld, Addr# #)
putWord w p s = case countDigits w of n -> (# putDigits n w p s, plusAddr# p n #)

wordEnc :: Word -> Encoding
wordEnc (W# w) = bounded 20# (putWord w)

intEnc :: Int -> Encoding
intEnc (I# i) = bounded 20# $ \p s ->
  if isTrue# (i >=# 0#)
    then putWord (int2Word# i) p s
    else putWord (int2Word# (negateInt# i)) (plusAddr# p 1#) (put8 p '-'# s)

integerEnc :: Integer -> Encoding
integerEnc (IS i) = intEnc (I# i)
integerEnc i = fromBuilder (BB.integerDec i)

-- | As aeson writes it: a whole number as such up to an exponent of 1024, and
-- any other with a point, and an exponent unless it is from 0.1 to 10,000,000.
numberEnc :: Number -> Encoding
numberEnc (Decimal c e)
  | e == 0 = integerEnc c
  | e > 0, e <= 1024 = integerEnc (c * 10 ^ e)
  | otherwise = decimalPoint (c < 0) (normalize (Decimal (abs c) e))

-- | A normalized number that is not negative, and whether to put a minus.
decimalPoint :: Bool -> Number -> Encoding
decimalPoint minus (Decimal c e)
  | minus = byte '-' <> digits
  | otherwise = digits
  where
    n = case c of
      IS i -> I# (countDigits (int2Word# i))
      _ -> decimalDigits c
    magnitude = n + e
    digits
      | c == 0 = fromBuilder (BB.string7 "0.0")
      | magnitude < 0 || magnitude > 7 = split (n - 1) <> byte 'e' <> intEnc (magnitude - 1)
      | e >= 0 = integerEnc (c * 10 ^ e) <> fromBuilder (BB.string7 ".0")
      | otherwise = split (negate e)
    -- the point before the last k digits
    split 0 = integerEnc c <> fromBuilder (BB.string7 ".0")
    split k
      | IS i <- c,
        k <= 18 = case 10 ^ k of
          W# t -> case quotRemWord# (int2Word# i) t of
            (# q, r #) | I# k' <- k -> bounded 40# $ \p s -> case putWord q p s of
              (# s1, p1 #) -> (# putDigits k' r (plusAddr# p1 1#) (put8 p1 '.'# s1), plusAddr# p1 (k' +# 1#) #)
      | otherwise = case splitAt (n - k) (show c) of
          (a, b) -> fromBuilder (BB.string7 ((if null a then "0" else a) ++ '.' : replicate (k - n) '0' ++ b))

doubleEnc :: Double -> Encoding
doubleEnc d
  | isNaN d = fromBuilder (BB.string7 "null")
  | isInfinite d = fromBuilder (BB.string7 (if d > 0 then "\"+inf\"" else "\"-inf\""))
  | otherwise = fromBuilder (BB.doubleDec d)

floatEnc :: Float -> Encoding
floatEnc d
  | isNaN d = fromBuilder (BB.string7 "null")
  | isInfinite d = fromBuilder (BB.string7 (if d > 0 then "\"+inf\"" else "\"-inf\""))
  | otherwise = fromBuilder (BB.floatDec d)

--------------------------------------------------------------------------------
-- Writing texts

-- | Whether one of eight bytes is a quote, a backslash or a control
-- character. The lowest bit set belongs to such a byte.
special :: Word64# -> Word64#
special x =
  ((x `subWord64#` lit 0x2020202020202020##) `or64#` zero (x `xor64#` lit 0x2222222222222222##) `or64#` zero (x `xor64#` lit 0x5c5c5c5c5c5c5c5c##))
    `and64#` not64# x
    `and64#` lit 0x8080808080808080##
  where
    lit = wordToWord64#
    zero y = y `subWord64#` lit 0x0101010101010101##
{-# INLINE special #-}

isNone :: Word64# -> Bool
isNone w = isTrue# (eqWord64# w (wordToWord64# 0##))
{-# INLINE isNone #-}

textEnc :: Text -> Encoding
textEnc t = Encoding (quoted 0# t)

-- | A name with its colon.
keyEnc :: Text -> Encoding
keyEnc t = Encoding (quoted 1# t)

-- | A comma, and a name with its colon.
commaKeyEnc :: Text -> Encoding
commaKeyEnc t = Encoding (quoted 2# t)

-- | A text in quotes: 0 alone, 1 with a colon after it, 2 with a comma before
-- it too.
quoted :: Int# -> Text -> MutVar# RealWorld Sink -> Addr# -> Addr# -> State# RealWorld -> (# State# RealWorld, Addr#, Addr# #)
quoted how (Text (TA.ByteArray a) (I# off) (I# len)) v p0 e0 s0 = case room v p0 e0 12# s0 of
  (# s1, p1, e1 #) -> case (if isTrue# (how ==# 2#) then (# put8 p1 ','# s1, plusAddr# p1 1# #) else (# s1, p1 #)) of
    (# s2, p2 #) -> pieces off (plusAddr# p2 1#) e1 (put8 p2 '"'# s2)
  where
    stop = off +# len
    room v' p e n s
      | isTrue# (minusAddr# e p >=# n) = (# s, p, e #)
      | otherwise = grow v' p n s
    -- four thousand bytes at a time, each with room for its bytes and the end
    pieces i p e s =
      let left = stop -# i
          n = if isTrue# (left <# 4000#) then left else 4000#
       in case room v p e (n +# 12#) s of
            (# s1, p1, e1 #) -> eights i (i +# n) p1 e1 s1
    eights i j p e s
      | isTrue# (i +# 8# <=# j) =
          let w = indexWord8ArrayAsWord64# a i
           in if isNone (special w)
                then eights (i +# 8#) j (plusAddr# p 8#) e (writeWord64OffAddr# p 0# w s)
                else escapes i j p e s
      | otherwise = ones i j p e s
    ones i j p e s
      | isTrue# (i ==# j) = if isTrue# (i ==# stop) then close p e s else pieces i p e s
      | otherwise =
          let w = indexWord8Array# a i
              c = word8ToWord# w
           in if plain c then ones (i +# 1#) j (plusAddr# p 1#) e (writeWord8OffAddr# p 0# w s) else escapes i j p e s
    close p e s
      | isTrue# (how ==# 0#) = (# put8 p '"'# s, plusAddr# p 1#, e #)
      | otherwise = (# writeCharOffAddr# p 1# ':'# (put8 p '"'# s), plusAddr# p 2#, e #)
    -- the rest of a piece that has an escape, sixteen bytes at a time
    escapes i j p e s
      | isTrue# (i ==# j) = pieces i p e s
      | otherwise =
          let k = if isTrue# (j -# i ># 16#) then i +# 16# else j
           in case room v p e 96# s of
                (# s1, p1, e1 #) -> case escape i k p1 s1 of (# s2, p2 #) -> escapes k j p2 e1 s2
    escape i k p s
      | isTrue# (i ==# k) = (# s, p #)
      | otherwise =
          let w = indexWord8Array# a i
              c = word8ToWord# w
              two x = escape (i +# 1#) k (plusAddr# p 2#) (writeCharOffAddr# p 1# x (put8 p '\\'# s))
           in if plain c
                then escape (i +# 1#) k (plusAddr# p 1#) (writeWord8OffAddr# p 0# w s)
                else case c of
                  0x22## -> two '"'#
                  0x5c## -> two '\\'#
                  0x0a## -> two 'n'#
                  0x0d## -> two 'r'#
                  0x09## -> two 't'#
                  _ ->
                    let hex x = indexCharOffAddr# "0123456789abcdef"# (word2Int# x)
                        s1 = writeCharOffAddr# p 3# '0'# (writeCharOffAddr# p 2# '0'# (writeCharOffAddr# p 1# 'u'# (put8 p '\\'# s)))
                     in escape (i +# 1#) k (plusAddr# p 6#) (writeCharOffAddr# p 5# (hex (and# c 15##)) (writeCharOffAddr# p 4# (hex (uncheckedShiftRL# c 4#)) s1))
    plain c = isTrue# (geWord# c 0x20##) && isTrue# (neWord# c 0x22##) && isTrue# (neWord# c 0x5c##)

--------------------------------------------------------------------------------
-- Writing values

listEnc :: (a -> Encoding) -> [a] -> Encoding
listEnc _ [] = byte '[' <> byte ']'
listEnc f (x0 : xs0) = byte '[' <> f x0 <> Encoding (go xs0) <> byte ']'
  where
    go [] _ p e s = (# s, p, e #)
    go (x : xs) v p e s = case byte ',' <> f x of
      Encoding g -> case g v p e s of (# s1, p1, e1 #) -> go xs v p1 e1 s1
{-# INLINE listEnc #-}

valueEnc :: Value -> Encoding
valueEnc x = Encoding (putValue x)

putValue :: Value -> MutVar# RealWorld Sink -> Addr# -> Addr# -> State# RealWorld -> (# State# RealWorld, Addr#, Addr# #)
putValue x v p e s = case x of
  String t -> quoted 0# t v p e s
  Number n -> with (numberEnc n)
  Bool True -> with (bounded 4# (\q z -> (# writeCharOffAddr# q 3# 'e'# (writeCharOffAddr# q 2# 'u'# (writeCharOffAddr# q 1# 'r'# (put8 q 't'# z))), plusAddr# q 4# #)))
  Bool False -> with (bounded 5# (\q z -> (# writeCharOffAddr# q 4# 'e'# (writeCharOffAddr# q 3# 's'# (writeCharOffAddr# q 2# 'l'# (writeCharOffAddr# q 1# 'a'# (put8 q 'f'# z)))), plusAddr# q 5# #)))
  Null -> with (bounded 4# (\q z -> (# writeCharOffAddr# q 3# 'l'# (writeCharOffAddr# q 2# 'l'# (writeCharOffAddr# q 1# 'u'# (put8 q 'n'# z))), plusAddr# q 4# #)))
  Array xs -> with (listEnc valueEnc xs)
  Object (Obj ks vs)
    | isTrue# (sizeofSmallArray# ks ==# 0#) -> with (byte '{' <> byte '}')
    | otherwise -> with (byte '{' <> Encoding (fields ks vs 0#) <> byte '}')
  where
    with (Encoding f) = f v p e s
    {-# INLINE with #-}
    fields ks vs i v' q f z
      | isTrue# (i >=# sizeofSmallArray# ks) = (# z, q, f #)
      | (# k #) <- indexSmallArray# ks i,
        (# y #) <- indexSmallArray# vs i =
          case quoted (if isTrue# (i ==# 0#) then 1# else 2#) k v' q f z of
            (# z1, q1, f1 #) -> case putValue y v' q1 f1 z1 of
              (# z2, q2, f2 #) -> fields ks vs (i +# 1#) v' q2 f2 z2

--------------------------------------------------------------------------------
-- The reader
--
-- Each function has the address of the document, its length, and an offset, and
-- returns the offset after what it read. A failure is the offset -1, with the
-- message in the place of the value. An offset is compared with the length
-- before the byte there is read.

-- | The value of a whole document.
readValue :: ByteString -> Either String Value
readValue (BI.BS fp (I# n)) = unsafeDupablePerformIO $ unsafeWithForeignPtr fp $ \(Ptr a) -> IO $ \s ->
  case value a n (spaces a n 0#) of
    (# i, v #)
      | isTrue# (i <# 0#) -> case v of
          String m -> (# s, Left (T.unpack m) #)
          _ -> (# s, Left "not JSON" #)
      | isTrue# (spaces a n i ==# n) -> (# s, Right v #)
      | otherwise -> (# s, Left "Trailing garbage" #)

peek :: Addr# -> Int# -> Word#
peek a i = word8ToWord# (indexWord8OffAddr# a i)
{-# INLINE peek #-}

spaces :: Addr# -> Int# -> Int# -> Int#
spaces a n i
  | isTrue# (i >=# n) = n
  | otherwise = case peek a i of
      0x20## -> spaces a n (i +# 1#)
      0x0a## -> spaces a n (i +# 1#)
      0x0d## -> spaces a n (i +# 1#)
      0x09## -> spaces a n (i +# 1#)
      _ -> i

failed :: Addr# -> Int# -> Int# -> String -> (# Int#, Value #)
failed a n i expected = case failure a n i expected of (# j, t #) -> (# j, String t #)
{-# NOINLINE failed #-}

failure :: Addr# -> Int# -> Int# -> String -> (# Int#, Text #)
failure a n i expected = case T.pack ("Unexpected " ++ found ++ ", expecting " ++ expected ++ " at byte " ++ show (I# i)) of !t -> (# -1#, t #)
  where
    found
      | isTrue# (i >=# n) = "end-of-input"
      | otherwise = show [C# (chr# (word2Int# (peek a i)))]
{-# NOINLINE failure #-}

-- | The value that begins here, where no space is.
value :: Addr# -> Int# -> Int# -> (# Int#, Value #)
value a n i
  | isTrue# (i >=# n) = failed a n i "JSON value"
  | otherwise = case peek a i of
      0x22## -> case string a n (i +# 1#) of (# j, !t #) -> (# j, String t #)
      0x7b## ->
        let j = spaces a n (i +# 1#)
         in if isTrue# (j <# n) && isTrue# (eqWord# (peek a j) 0x7d##)
              then (# j +# 1#, Object objectEmpty #)
              else record a n j 0# NoField
      0x5b## ->
        let j = spaces a n (i +# 1#)
         in if isTrue# (j <# n) && isTrue# (eqWord# (peek a j) 0x5d##)
              then (# j +# 1#, Array [] #)
              else items a n j []
      0x74## | word 1# 0x72## && word 2# 0x75## && word 3# 0x65## -> (# i +# 4#, Bool True #)
      0x66## | word 1# 0x61## && word 2# 0x6c## && word 3# 0x73## && word 4# 0x65## -> (# i +# 5#, Bool False #)
      0x6e## | word 1# 0x75## && word 2# 0x6c## && word 3# 0x6c## -> (# i +# 4#, Null #)
      0x2d## -> number a n True (i +# 1#)
      c
        | isDigit# c -> number a n False i
        | otherwise -> failed a n i "JSON value"
  where
    word k c = isTrue# (i +# k <# n) && isTrue# (eqWord# (peek a (i +# k)) c)
    {-# INLINE word #-}

isDigit# :: Word# -> Bool
isDigit# c = isTrue# (leWord# (minusWord# c 48##) 9##)
{-# INLINE isDigit# #-}

items :: Addr# -> Int# -> Int# -> [Value] -> (# Int#, Value #)
items a n i acc = case value a n i of
  (# j, !v #)
    | isTrue# (j <# 0#) -> (# j, v #)
    | otherwise ->
        let k = spaces a n j
         in if isTrue# (k >=# n)
              then failed a n k "',' or ']'"
              else case peek a k of
                0x2c## -> items a n (spaces a n (k +# 1#)) (v : acc)
                0x5d## -> case reverse (v : acc) of !xs -> (# k +# 1#, Array xs #)
                _ -> failed a n k "',' or ']'"

record :: Addr# -> Int# -> Int# -> Int# -> Fields -> (# Int#, Value #)
record a n i count acc
  | isTrue# (i >=# n) = failed a n i "record key literal"
  | 0x22## <- peek a i = case string a n (i +# 1#) of
      (# j, !key #)
        | isTrue# (j <# 0#) -> (# j, String key #)
        | otherwise ->
            let k = spaces a n j
             in if isTrue# (k >=# n) || isTrue# (neWord# (peek a k) 0x3a##)
                  then failed a n k "':'"
                  else case value a n (spaces a n (k +# 1#)) of
                    (# l, !v #)
                      | isTrue# (l <# 0#) -> (# l, v #)
                      | otherwise ->
                          let m = spaces a n l
                           in if isTrue# (m >=# n)
                                then failed a n m "',' or '}'"
                                else case peek a m of
                                  0x2c## -> record a n (spaces a n (m +# 1#)) (count +# 1#) (Field key v acc)
                                  0x7d## -> case fromFields (count +# 1#) (Field key v acc) of !o -> (# m +# 1#, Object o #)
                                  _ -> failed a n m "',' or '}'"
  | otherwise = failed a n i "record key literal"

--------------------------------------------------------------------------------
-- Reading texts

-- | The text whose first byte is here, after its quote.
string :: Addr# -> Int# -> Int# -> (# Int#, Text #)
string a n i0 = eights i0 (wordToWord64# 0##)
  where
    eights i high
      | isTrue# (i +# 8# <=# n) =
          let w = littleEndian (indexWord64OffAddr# (plusAddr# a i) 0#)
              hit = special w
           in if isNone hit
                then eights (i +# 8#) (high `or64#` w)
                else at (i +# uncheckedIShiftRL# (word2Int# (ctz64# hit)) 3#) (high `or64#` w)
      | otherwise = ones i high
    ones i high
      | isTrue# (i >=# n) = failure a n i "the end of a string"
      | otherwise =
          let c = peek a i
           in if isTrue# (geWord# c 0x20##) && isTrue# (neWord# c 0x22##) && isTrue# (neWord# c 0x5c##)
                then ones (i +# 1#) (high `or64#` wordToWord64# c)
                else at i high
    at i high = case peek a i of
      0x22## | isValid high i0 i -> (# i +# 1#, copied i0 (i -# i0) #)
      0x5c## -> skipping (i +# 1#)
      0x22## -> failure a n i0 "valid UTF-8"
      _ -> failure a n i "no control character in a string"
    -- the first byte of an escape is here: find the end, then write the text
    skipping i
      | isTrue# (i >=# n) = failure a n i "the end of a string"
      | otherwise = rest (i +# 1#)
    rest i
      | isTrue# (i >=# n) = failure a n i "the end of a string"
      | otherwise = case peek a i of
          0x22##
            | isValid (wordToWord64# 0x80##) i0 i -> unescaped i
            | otherwise -> failure a n i0 "valid UTF-8"
          0x5c## -> skipping (i +# 1#)
          c
            | isTrue# (ltWord# c 0x20##) -> failure a n i "no control character in a string"
            | otherwise -> rest (i +# 1#)
    isValid high i j =
      isNone (high `and64#` wordToWord64# 0x8080808080808080##)
        || isValidUtf8ByteString (BI.BS (ForeignPtr (plusAddr# a i) FinalPtr) (I# (j -# i)))
    copied i len = case runRW# (\s -> case newByteArray# len s of (# s1, m #) -> unsafeFreezeByteArray# m (copyAddrToByteArray# (plusAddr# a i) m 0# len s1)) of
      (# _, b #) -> Text (TA.ByteArray b) 0 (I# len)
    -- an escape is never shorter than what it stands for
    unescaped end = case runRW# (\s -> case newByteArray# (end -# i0) s of (# s1, m #) -> escapes m end i0 0# s1) of
      (# _, j, t #) -> (# j, t #)
    escapes m end i o s
      | isTrue# (i ==# end) = case shrinkMutableByteArray# m o s of
          s1 -> case unsafeFreezeByteArray# m s1 of
            (# s2, b #) -> (# s2, end +# 1#, if isTrue# (o ==# 0#) then T.empty else Text (TA.ByteArray b) 0 (I# o) #)
      | otherwise = case peek a i of
          0x5c## ->
            let one c = escapes m end (i +# 2#) (o +# 1#) (writeCharArray# m o c s)
             in case peek a (i +# 1#) of
                  0x22## -> one '"'#
                  0x5c## -> one '\\'#
                  0x2f## -> one '/'#
                  0x62## -> one '\b'#
                  0x66## -> one '\f'#
                  0x6e## -> one '\n'#
                  0x72## -> one '\r'#
                  0x74## -> one '\t'#
                  0x75## -> case hex4 end (i +# 2#) of
                    u
                      | isTrue# (u <# 0#) -> wrong i s
                      | isTrue# (u <# 0x80#) -> escapes m end (i +# 6#) (o +# 1#) (byteAt m o u s)
                      | isTrue# (u <# 0x800#) ->
                          escapes m end (i +# 6#) (o +# 2#) (byteAt m (o +# 1#) (tail6 u 0#) (byteAt m o (0xc0# +# uncheckedIShiftRL# u 6#) s))
                      | isTrue# (u <# 0xd800#) || isTrue# (u ># 0xdfff#) ->
                          escapes m end (i +# 6#) (o +# 3#) (byteAt m (o +# 2#) (tail6 u 0#) (byteAt m (o +# 1#) (tail6 u 6#) (byteAt m o (0xe0# +# uncheckedIShiftRL# u 12#) s)))
                      | isTrue# (u <# 0xdc00#),
                        isTrue# (i +# 7# <# end),
                        0x5c## <- peek a (i +# 6#),
                        0x75## <- peek a (i +# 7#) ->
                          let l = hex4 end (i +# 8#)
                              c = 0x10000# +# uncheckedIShiftL# (u -# 0xd800#) 10# +# (l -# 0xdc00#)
                           in if isTrue# (l >=# 0xdc00#) && isTrue# (l <=# 0xdfff#)
                                then escapes m end (i +# 12#) (o +# 4#) (byteAt m (o +# 3#) (tail6 c 0#) (byteAt m (o +# 2#) (tail6 c 6#) (byteAt m (o +# 1#) (tail6 c 12#) (byteAt m o (0xf0# +# uncheckedIShiftRL# c 18#) s))))
                                else wrong i s
                      | otherwise -> wrong i s
                  _ -> wrong i s
          c -> escapes m end (i +# 1#) (o +# 1#) (writeWord8Array# m o (wordToWord8# c) s)
    wrong i s = case failure a n i "a valid escape" of (# j, t #) -> (# s, j, t #)
    byteAt m o c = writeWord8Array# m o (wordToWord8# (int2Word# c))
    tail6 c k = 0x80# +# word2Int# (and# (int2Word# (uncheckedIShiftRL# c k)) 0x3f##)
    hex4 end i
      | isTrue# (i +# 4# ># end) = -1#
      | otherwise = digit (digit (digit (digit 0# (peek a i)) (peek a (i +# 1#))) (peek a (i +# 2#))) (peek a (i +# 3#))
    digit acc c
      | isTrue# (acc <# 0#) = -1#
      | isDigit# c = acc *# 16# +# (word2Int# c -# 48#)
      | isTrue# (leWord# (minusWord# (or# c 0x20##) 97##) 5##) = acc *# 16# +# (word2Int# (or# c 0x20##) -# 87#)
      | otherwise = -1#

littleEndian :: Word64# -> Word64#
littleEndian w = case Host.targetByteOrder of
  Host.LittleEndian -> w
  Host.BigEndian -> byteSwap64# w
{-# INLINE littleEndian #-}

--------------------------------------------------------------------------------
-- Reading numbers

-- | The number whose first digit is here, after its minus if it has one.
number :: Addr# -> Int# -> Bool -> Int# -> (# Int#, Value #)
number a n minus i0
  | isTrue# (i0 >=# n) || not (isDigit# (peek a i0)) = failed a n i0 "number"
  | otherwise = case digits i0 0## of
      (# i1, m1 #)
        | isTrue# (i1 -# i0 ># 1#), 0x30## <- peek a i0 -> failed a n i0 "number without leading zero"
        | isTrue# (i1 <# n),
          0x2e## <- peek a i1 -> case digits (i1 +# 1#) m1 of
            (# i2, m2 #)
              | isTrue# (i2 ==# (i1 +# 1#)) -> failed a n i2 "digit after the point"
              | otherwise -> scaled i2 (i2 -# i1 -# 1#) (if isTrue# (i2 -# i0 <=# 19#) then whole m2 else signed (long i0 i1 * 10 ^ I# (i2 -# i1 -# 1#) + long (i1 +# 1#) i2))
        | otherwise -> scaled i1 0# (if isTrue# (i1 -# i0 <=# 18#) then whole m1 else signed (long i0 i1))
  where
    digits i m
      | isTrue# (i <# n),
        c <- minusWord# (peek a i) 48##,
        isTrue# (leWord# c 9##) =
          digits (i +# 1#) (plusWord# (timesWord# m 10##) c)
      | otherwise = (# i, m #)
    whole m = IS (if minus then negateInt# (word2Int# m) else word2Int# m)
    signed c = if minus then negate c else c
    -- halves, so that a long number takes no quadratic time
    long i j
      | isTrue# (j -# i <=# 18#) = toInteger (W# (short i j 0##))
      | otherwise =
          let h = uncheckedIShiftRL# (j -# i) 1#
           in long i (j -# h) * 10 ^ I# h + long (j -# h) j
    short i j m
      | isTrue# (i ==# j) = m
      | otherwise = short (i +# 1#) j (plusWord# (timesWord# m 10##) (minusWord# (peek a i) 48##))
    scaled i places c
      | isTrue# (i <# n),
        isTrue# (eqWord# (or# (peek a i) 0x20##) 0x65##) =
          let j = i +# 1#
              sign = if isTrue# (j <# n) then peek a j else 0##
              k = if isTrue# (eqWord# sign 0x2b##) || isTrue# (eqWord# sign 0x2d##) then j +# 1# else j
           in case power k 0# of
                (# l, x #)
                  | isTrue# (l ==# k) -> failed a n l "digit in the exponent"
                  | otherwise -> done l c ((if isTrue# (eqWord# sign 0x2d##) then negateInt# x else x) -# places)
      | otherwise = done i c (negateInt# places)
    done :: Int# -> Integer -> Int# -> (# Int#, Value #)
    done i !c e = (# i, Number (Decimal c (I# e)) #)
    -- it stays at 10^17 and more: no exponent that large differs in use
    power i x
      | isTrue# (i <# n), c <- peek a i, isDigit# c = power (i +# 1#) (if isTrue# (x ># 100000000000000000#) then x else x *# 10# +# (word2Int# c -# 48#))
      | otherwise = (# i, x #)
