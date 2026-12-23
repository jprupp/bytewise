{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

-- |
-- Module      : Data.Bytewise.Json
-- Description : JSON, written straight to its bytes and read in one pass
--
-- The names and the output are those of @aeson@, so that a program moves from
-- one to the other by its imports. What differs:
--
-- * a 'Key' is a 'Text', and an 'Array' is a list;
-- * a number is a t'Number' of this module, not a @Scientific@;
-- * no instance is derived by "GHC.Generics";
-- * the messages of a document that is not JSON are other ones.
--
-- The functions of an 'Object' are in "Data.Bytewise.Json.KeyMap".
module Data.Bytewise.Json
  ( -- * Values
    Value (..),
    Object,
    Array,
    Key,
    Pair,
    object,

    -- * Numbers
    Number,
    decimal,
    scientific,
    coefficient,
    base10Exponent,
    normalize,
    isInteger,
    isFloating,
    floatingOrInteger,
    toBoundedInteger,
    toBoundedRealFloat,
    toRealFloat,
    fromFloatDigits,

    -- * Classes
    ToJSON (..),
    FromJSON (..),
    ToJSONKey (..),
    FromJSONKey (..),

    -- * To and from bytes
    encode,
    encodeStrict,
    encodeFile,
    decode,
    decode',
    decodeStrict,
    decodeStrict',
    decodeStrictText,
    decodeFileStrict,
    decodeFileStrict',
    eitherDecode,
    eitherDecode',
    eitherDecodeStrict,
    eitherDecodeStrict',
    eitherDecodeStrictText,
    eitherDecodeFileStrict,
    eitherDecodeFileStrict',

    -- * Writing
    Encoding,
    Series,
    KeyValue (..),
    pairs,
    pair,
    encodingToLazyByteString,
    encodingToStrictByteString,
    fromEncoding,
    unsafeToEncoding,
    unsafeBytes,
    hex,
    hexReversed,
    null_,
    bool,
    text,
    lazyText,
    string,
    int,
    int8,
    int16,
    int32,
    int64,
    word,
    word8,
    word16,
    word32,
    word64,
    integer,
    number,
    double,
    float,
    list,
    dict,
    value,
    emptyArray_,
    emptyObject_,

    -- * Reading
    Parser,
    Result (..),
    JSONPath,
    JSONPathElement (..),
    parse,
    parseMaybe,
    parseEither,
    fromJSON,
    (.:),
    (.:?),
    (.:!),
    (.!=),
    (<?>),
    explicitParseField,
    explicitParseFieldMaybe,
    parseField,
    listParser,
    withObject,
    withText,
    withArray,
    withNumber,
    withBool,
    typeMismatch,
    unexpected,
    prependFailure,
    parserThrowError,
    formatError,
  )
where

import Control.Applicative (Alternative (..))
import Control.DeepSeq (NFData (..))
import Control.Monad (MonadPlus)
import Control.Monad.Fix (MonadFix (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Builder (Builder)
import Data.ByteString.Lazy qualified as L
import Data.ByteString.Short (ShortByteString)
import Data.Bytewise.Json.Internal
import Data.Char (isAlpha, isAlphaNum)
import Data.Functor.Identity (Identity (..))
import Data.Int (Int16, Int32, Int64, Int8)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Lazy qualified as TL
import Data.Word (Word16, Word32, Word64, Word8)
import Numeric.Natural (Natural)

--------------------------------------------------------------------------------
-- Values

type Pair = (Key, Value)

-- | Of two equal names the later one counts.
object :: [Pair] -> Value
object = Object . objectFromList

--------------------------------------------------------------------------------
-- Numbers

-- | A whole number times a power of ten.
decimal, scientific :: Integer -> Int -> Number
decimal = Decimal
scientific = Decimal

isInteger, isFloating :: Number -> Bool
isInteger = isWhole
isFloating = not . isWhole

-- | A whole number, or else the nearest floating number. A whole number with an
-- exponent above 1024 is not computed out: it is given as an infinity.
floatingOrInteger :: (RealFloat r, Integral i) => Number -> Either r i
floatingOrInteger n = maybe (Left (toRealFloatNumber n)) (Right . fromInteger) (integerOf 1024 n)

-- | The whole number if it is one of the type, for a number of any exponent.
toBoundedInteger :: forall i. (Integral i, Bounded i) => Number -> Maybe i
toBoundedInteger n = case integerOf 400 n of
  Just i | i >= toInteger (minBound :: i), i <= toInteger (maxBound :: i) -> Just (fromInteger i)
  _ -> Nothing
{-# INLINE toBoundedInteger #-}

toRealFloat :: (RealFloat a) => Number -> a
toRealFloat = toRealFloatNumber

-- | The floating number, or what it would be, a zero or an infinity, if it is
-- out of the range.
toBoundedRealFloat :: (RealFloat a) => Number -> Either a a
toBoundedRealFloat n
  | isInfinite d || (d == 0 && coefficient n /= 0) = Left d
  | otherwise = Right d
  where
    d = toRealFloatNumber n

-- | The shortest decimal that is read as the same floating number.
fromFloatDigits :: (RealFloat a) => a -> Number
fromFloatDigits = fromDouble

--------------------------------------------------------------------------------
-- Writing

-- | Fields of an object, with the commas between them.
data Series = NoSeries | Series Encoding

instance Semigroup Series where
  NoSeries <> b = b
  a <> NoSeries = a
  Series a <> Series b = Series (a <> byte ',' <> b)
  {-# INLINE (<>) #-}

instance Monoid Series where
  mempty = NoSeries

-- | What a field may be part of: a t'Series', or the list for 'object'.
class KeyValue kv where
  (.=) :: (ToJSON v) => Key -> v -> kv

infixr 8 .=

instance KeyValue Series where
  k .= v = Series (keyEnc k <> toEncoding v)
  {-# INLINE (.=) #-}

instance (key ~ Text, v' ~ Value) => KeyValue (key, v') where
  k .= v = (k, toJSON v)
  {-# INLINE (.=) #-}

pair :: Key -> Encoding -> Series
pair k v = Series (keyEnc k <> v)
{-# INLINE pair #-}

pairs :: Series -> Encoding
pairs NoSeries = emptyObject_
pairs (Series s) = byte '{' <> s <> byte '}'
{-# INLINE pairs #-}

encodingToLazyByteString :: Encoding -> L.ByteString
encodingToLazyByteString = toLazyBytes

encodingToStrictByteString :: Encoding -> ByteString
encodingToStrictByteString = toStrictBytes

fromEncoding :: Encoding -> Builder
fromEncoding = toBuilder

-- | The bytes of a builder, which must be JSON.
unsafeToEncoding :: Builder -> Encoding
unsafeToEncoding = fromBuilder

-- | These bytes, which must be JSON.
unsafeBytes :: ByteString -> Encoding
unsafeBytes = rawBytes

-- | Bytes as a text in hex, in lowercase.
hex :: ByteString -> Encoding
hex = hexEnc

-- | Bytes as a text in hex, in lowercase, the last byte first: how Bitcoin
-- shows a hash.
hexReversed :: ShortByteString -> Encoding
hexReversed = hexReversedEnc

null_, emptyArray_, emptyObject_ :: Encoding
null_ = valueEnc Null
emptyArray_ = byte '[' <> byte ']'
emptyObject_ = byte '{' <> byte '}'

bool :: Bool -> Encoding
bool = valueEnc . Bool

text :: Text -> Encoding
text = textEnc

lazyText :: TL.Text -> Encoding
lazyText = textEnc . TL.toStrict

string :: String -> Encoding
string = textEnc . T.pack

int :: Int -> Encoding
int = intEnc

int8 :: Int8 -> Encoding
int8 = intEnc . fromIntegral

int16 :: Int16 -> Encoding
int16 = intEnc . fromIntegral

int32 :: Int32 -> Encoding
int32 = intEnc . fromIntegral

int64 :: Int64 -> Encoding
int64 = integerEnc . toInteger

word :: Word -> Encoding
word = wordEnc

word8 :: Word8 -> Encoding
word8 = wordEnc . fromIntegral

word16 :: Word16 -> Encoding
word16 = wordEnc . fromIntegral

word32 :: Word32 -> Encoding
word32 = wordEnc . fromIntegral

word64 :: Word64 -> Encoding
word64 = wordEnc . fromIntegral

integer :: Integer -> Encoding
integer = integerEnc

number :: Number -> Encoding
number = numberEnc

double :: Double -> Encoding
double = doubleEnc

float :: Float -> Encoding
float = floatEnc

list :: (a -> Encoding) -> [a] -> Encoding
list = listEnc
{-# INLINE list #-}

-- | An object of the fields that a fold gives: how to write a name and a
-- value, a fold with the name, and what it folds.
dict :: (k -> Key) -> (v -> Encoding) -> (forall a. (k -> v -> a -> a) -> a -> m -> a) -> m -> Encoding
dict name val fold = pairs . fold (\k v s -> pair (name k) (val v) <> s) mempty
{-# INLINE dict #-}

value :: Value -> Encoding
value = valueEnc

--------------------------------------------------------------------------------
-- The parser

data JSONPathElement = Key !Key | Index !Int
  deriving (Eq, Ord, Show)

type JSONPath = [JSONPathElement]

-- | What reading a value gave.
data Parser a = Failed JSONPath String | Parsed a

instance Functor Parser where
  fmap f = \case
    Parsed a -> Parsed (f a)
    Failed p m -> Failed p m
  {-# INLINE fmap #-}

instance Applicative Parser where
  pure = Parsed
  {-# INLINE pure #-}
  Parsed f <*> a = fmap f a
  Failed p m <*> _ = Failed p m
  {-# INLINE (<*>) #-}

instance Monad Parser where
  Parsed a >>= f = f a
  Failed p m >>= _ = Failed p m
  {-# INLINE (>>=) #-}

instance MonadFail Parser where
  fail = Failed []

instance MonadFix Parser where
  mfix f = r
    where
      r = f (case r of Parsed a -> a; Failed _ m -> error m)

instance Alternative Parser where
  empty = fail "empty"
  Failed _ _ <|> b = b
  a <|> _ = a
  {-# INLINE (<|>) #-}

instance MonadPlus Parser

instance Semigroup (Parser a) where
  (<>) = (<|>)

instance Monoid (Parser a) where
  mempty = fail "mempty"

data Result a = Error String | Success a
  deriving (Eq, Show)

instance Functor Result where
  fmap f = \case
    Success a -> Success (f a)
    Error m -> Error m

instance Applicative Result where
  pure = Success
  Success f <*> a = fmap f a
  Error m <*> _ = Error m

instance Monad Result where
  Success a >>= f = f a
  Error m >>= _ = Error m

instance MonadFail Result where
  fail = Error

instance (NFData a) => NFData (Result a) where
  rnf (Success a) = rnf a
  rnf (Error m) = rnf m

parse :: (a -> Parser b) -> a -> Result b
parse f a = case f a of
  Parsed b -> Success b
  Failed _ m -> Error m

parseMaybe :: (a -> Parser b) -> a -> Maybe b
parseMaybe f a = case f a of
  Parsed b -> Just b
  Failed _ _ -> Nothing

-- | A failure tells the place in the document.
parseEither :: (a -> Parser b) -> a -> Either String b
parseEither f a = case f a of
  Parsed b -> Right b
  Failed p m -> Left (formatError p m)

fromJSON :: (FromJSON a) => Value -> Result a
fromJSON = parse parseJSON

formatError :: JSONPath -> String -> String
formatError path m = "Error in $" ++ concatMap element path ++ ": " ++ m
  where
    element = \case
      Index i -> '[' : shows i "]"
      Key k
        | c : r <- T.unpack k, isAlpha c || c == '_', all (\x -> isAlphaNum x || x == '_') r -> '.' : c : r
        | otherwise -> "['" ++ concatMap escape (T.unpack k) ++ "']"
    escape '\'' = "\\'"
    escape '\\' = "\\\\"
    escape c = [c]

-- | The place of what a parser reads, for its failure.
(<?>) :: Parser a -> JSONPathElement -> Parser a
p <?> e = case p of
  Failed path m -> Failed (e : path) m
  _ -> p
{-# INLINE (<?>) #-}

infixl 9 <?>

explicitParseField :: (Value -> Parser a) -> Object -> Key -> Parser a
explicitParseField f o k = case objectLookup k o of
  Nothing -> missing k
  Just v -> f v <?> Key k
{-# INLINE explicitParseField #-}

missing :: Key -> Parser a
missing k = fail ("key " ++ show k ++ " not found")
{-# NOINLINE missing #-}

explicitParseFieldMaybe :: (Value -> Parser a) -> Object -> Key -> Parser (Maybe a)
explicitParseFieldMaybe f o k = case objectLookup k o of
  Nothing -> pure Nothing
  Just Null -> pure Nothing
  Just v -> Just <$> f v <?> Key k
{-# INLINE explicitParseFieldMaybe #-}

parseField :: (FromJSON a) => Object -> Key -> Parser a
parseField = (.:)

-- | A field that must be there.
(.:) :: (FromJSON a) => Object -> Key -> Parser a
(.:) = explicitParseField parseJSON
{-# INLINE (.:) #-}

-- | A field that may be absent or null.
(.:?) :: (FromJSON a) => Object -> Key -> Parser (Maybe a)
(.:?) = explicitParseFieldMaybe parseJSON
{-# INLINE (.:?) #-}

-- | A field that may be absent, but a null is given to its parser.
(.:!) :: (FromJSON a) => Object -> Key -> Parser (Maybe a)
o .:! k = case objectLookup k o of
  Nothing -> pure Nothing
  Just v -> Just <$> parseJSON v <?> Key k
{-# INLINE (.:!) #-}

(.!=) :: Parser (Maybe a) -> a -> Parser a
p .!= d = maybe d id <$> p
{-# INLINE (.!=) #-}

listParser :: (Value -> Parser a) -> Value -> Parser [a]
listParser f = withArray "[]" (parseItems f)
{-# INLINE listParser #-}

parseItems :: (Value -> Parser a) -> [Value] -> Parser [a]
parseItems f = go 0 []
  where
    go !_ acc [] = Parsed (reverse acc)
    go i acc (v : r) = case f v of
      Parsed a -> go (i + 1) (a : acc) r
      Failed p m -> Failed (Index i : p) m
{-# INLINE parseItems #-}

withObject :: String -> (Object -> Parser a) -> Value -> Parser a
withObject name f = \case
  Object o -> f o
  v -> mismatch name "Object" v
{-# INLINE withObject #-}

withText :: String -> (Text -> Parser a) -> Value -> Parser a
withText name f = \case
  String t -> f t
  v -> mismatch name "String" v
{-# INLINE withText #-}

withArray :: String -> (Array -> Parser a) -> Value -> Parser a
withArray name f = \case
  Array xs -> f xs
  v -> mismatch name "Array" v
{-# INLINE withArray #-}

withNumber :: String -> (Number -> Parser a) -> Value -> Parser a
withNumber name f = \case
  Number n -> f n
  v -> mismatch name "Number" v
{-# INLINE withNumber #-}

withBool :: String -> (Bool -> Parser a) -> Value -> Parser a
withBool name f = \case
  Bool b -> f b
  v -> mismatch name "Boolean" v
{-# INLINE withBool #-}

mismatch :: String -> String -> Value -> Parser a
mismatch name expected v = prependFailure ("parsing " ++ name ++ " failed, ") (typeMismatch expected v)
{-# NOINLINE mismatch #-}

typeMismatch :: String -> Value -> Parser a
typeMismatch expected v = fail ("expected " ++ expected ++ ", but encountered " ++ typeOf v)

unexpected :: Value -> Parser a
unexpected v = fail ("unexpected " ++ typeOf v)

typeOf :: Value -> String
typeOf = \case
  Object _ -> "Object"
  Array _ -> "Array"
  String _ -> "String"
  Number _ -> "Number"
  Bool _ -> "Boolean"
  Null -> "Null"

prependFailure :: String -> Parser a -> Parser a
prependFailure s = \case
  Failed p m -> Failed p (s ++ m)
  a -> a

parserThrowError :: JSONPath -> String -> Parser a
parserThrowError = Failed

--------------------------------------------------------------------------------
-- To and from bytes

encode :: (ToJSON a) => a -> L.ByteString
encode = toLazyBytes . toEncoding

encodeStrict :: (ToJSON a) => a -> ByteString
encodeStrict = toStrictBytes . toEncoding

encodeFile :: (ToJSON a) => FilePath -> a -> IO ()
encodeFile path = L.writeFile path . encode

eitherDecodeStrict, eitherDecodeStrict' :: (FromJSON a) => ByteString -> Either String a
eitherDecodeStrict b = readValue b >>= parseEither parseJSON
{-# INLINE eitherDecodeStrict #-}
eitherDecodeStrict' = eitherDecodeStrict

eitherDecode, eitherDecode' :: (FromJSON a) => L.ByteString -> Either String a
eitherDecode = eitherDecodeStrict . L.toStrict
eitherDecode' = eitherDecode

eitherDecodeStrictText :: (FromJSON a) => Text -> Either String a
eitherDecodeStrictText = eitherDecodeStrict . TE.encodeUtf8

decodeStrict, decodeStrict' :: (FromJSON a) => ByteString -> Maybe a
decodeStrict = either (const Nothing) Just . eitherDecodeStrict
decodeStrict' = decodeStrict

decode, decode' :: (FromJSON a) => L.ByteString -> Maybe a
decode = decodeStrict . L.toStrict
decode' = decode

decodeStrictText :: (FromJSON a) => Text -> Maybe a
decodeStrictText = decodeStrict . TE.encodeUtf8

decodeFileStrict, decodeFileStrict' :: (FromJSON a) => FilePath -> IO (Maybe a)
decodeFileStrict = fmap decodeStrict . B.readFile
decodeFileStrict' = decodeFileStrict

eitherDecodeFileStrict, eitherDecodeFileStrict' :: (FromJSON a) => FilePath -> IO (Either String a)
eitherDecodeFileStrict = fmap eitherDecodeStrict . B.readFile
eitherDecodeFileStrict' = eitherDecodeFileStrict

--------------------------------------------------------------------------------
-- Classes

-- | A type that is written as JSON. Give 'toEncoding' too where speed counts:
-- it writes the bytes without a 'Value' between, and may write the fields in
-- an order of its own.
class ToJSON a where
  toJSON :: a -> Value

  toEncoding :: a -> Encoding
  toEncoding = valueEnc . toJSON
  {-# INLINE toEncoding #-}

  toJSONList :: [a] -> Value
  toJSONList = Array . map toJSON

  toEncodingList :: [a] -> Encoding
  toEncodingList = listEnc toEncoding
  {-# INLINE toEncodingList #-}

  {-# MINIMAL toJSON #-}

-- | A type that is read from JSON.
class FromJSON a where
  parseJSON :: Value -> Parser a

  parseJSONList :: Value -> Parser [a]
  parseJSONList = listParser parseJSON

-- | A type that is the name of a field in the JSON of a 'Map'.
class ToJSONKey k where
  toJSONKey :: k -> Key

class FromJSONKey k where
  fromJSONKey :: Key -> Parser k

instance ToJSONKey Text where toJSONKey = id

instance FromJSONKey Text where fromJSONKey = pure

instance ToJSON Value where
  toJSON = id
  toEncoding = valueEnc

instance FromJSON Value where
  parseJSON = pure
  {-# INLINE parseJSON #-}

instance ToJSON Object where toJSON = Object

instance FromJSON Object where parseJSON = withObject "Object" pure

instance ToJSON Bool where
  toJSON = Bool
  toEncoding = bool

instance FromJSON Bool where parseJSON = withBool "Bool" pure

instance ToJSON Text where
  toJSON = String
  toEncoding = textEnc

instance FromJSON Text where parseJSON = withText "Text" pure

instance ToJSON TL.Text where toJSON = String . TL.toStrict

instance FromJSON TL.Text where parseJSON = withText "Lazy Text" (pure . TL.fromStrict)

instance ToJSON Char where
  toJSON = String . T.singleton
  toJSONList = String . T.pack
  toEncodingList = string

instance FromJSON Char where
  parseJSON = withText "Char" $ \t -> case T.unpack t of
    [c] -> pure c
    _ -> fail "parsing Char failed, expected a string of length 1"
  parseJSONList = withText "String" (pure . T.unpack)

instance ToJSON () where toJSON () = Array []

instance FromJSON () where
  parseJSON = withArray "()" $ \case
    [] -> pure ()
    _ -> fail "parsing () failed, expected an empty array"

instance (ToJSON a) => ToJSON [a] where
  toJSON = toJSONList
  toEncoding = toEncodingList
  {-# INLINE toEncoding #-}

instance (FromJSON a) => FromJSON [a] where
  parseJSON = parseJSONList
  {-# INLINE parseJSON #-}

instance (ToJSON a) => ToJSON (NonEmpty a) where
  toJSON = toJSON . NE.toList
  toEncoding = toEncoding . NE.toList

instance (FromJSON a) => FromJSON (NonEmpty a) where
  parseJSON v =
    listParser parseJSON v >>= \case
      x : xs -> pure (x :| xs)
      [] -> fail "parsing NonEmpty failed, unexpected empty list"

instance (Ord a, ToJSON a) => ToJSON (Set a) where
  toJSON = toJSON . Set.toAscList
  toEncoding = toEncoding . Set.toAscList

instance (Ord a, FromJSON a) => FromJSON (Set a) where
  parseJSON = fmap Set.fromList . listParser parseJSON

instance (ToJSON a) => ToJSON (Maybe a) where
  toJSON = maybe Null toJSON
  toEncoding = \case
    Nothing -> null_
    Just a -> toEncoding a
  {-# INLINE toEncoding #-}

instance (FromJSON a) => FromJSON (Maybe a) where
  parseJSON = \case
    Null -> pure Nothing
    v -> Just <$> parseJSON v
  {-# INLINE parseJSON #-}

instance (ToJSON a, ToJSON b) => ToJSON (Either a b) where
  toJSON = either (\a -> object ["Left" .= a]) (\b -> object ["Right" .= b])
  toEncoding = either (\a -> pairs ("Left" .= a)) (\b -> pairs ("Right" .= b))

instance (FromJSON a, FromJSON b) => FromJSON (Either a b) where
  parseJSON = withObject "Either" $ \o -> case objectToList o of
    [("Left", v)] -> Left <$> parseJSON v <?> Key "Left"
    [("Right", v)] -> Right <$> parseJSON v <?> Key "Right"
    _ -> fail "expected an object with a single property where the property key should be either \"Left\" or \"Right\""

instance (ToJSON a) => ToJSON (Identity a) where
  toJSON = toJSON . runIdentity
  toEncoding = toEncoding . runIdentity

instance (FromJSON a) => FromJSON (Identity a) where parseJSON = fmap Identity . parseJSON

instance (ToJSON a, ToJSON b) => ToJSON (a, b) where
  toJSON (a, b) = Array [toJSON a, toJSON b]
  toEncoding (a, b) = byte '[' <> toEncoding a <> byte ',' <> toEncoding b <> byte ']'

instance (FromJSON a, FromJSON b) => FromJSON (a, b) where
  parseJSON = withArray "(a, b)" $ \case
    [a, b] -> (,) <$> parseJSON a <?> Index 0 <*> parseJSON b <?> Index 1
    xs -> wrongLength "(a, b)" 2 xs

instance (ToJSON a, ToJSON b, ToJSON c) => ToJSON (a, b, c) where
  toJSON (a, b, c) = Array [toJSON a, toJSON b, toJSON c]
  toEncoding (a, b, c) = byte '[' <> toEncoding a <> byte ',' <> toEncoding b <> byte ',' <> toEncoding c <> byte ']'

instance (FromJSON a, FromJSON b, FromJSON c) => FromJSON (a, b, c) where
  parseJSON = withArray "(a, b, c)" $ \case
    [a, b, c] -> (,,) <$> parseJSON a <?> Index 0 <*> parseJSON b <?> Index 1 <*> parseJSON c <?> Index 2
    xs -> wrongLength "(a, b, c)" 3 xs

wrongLength :: String -> Int -> [Value] -> Parser a
wrongLength name n xs = fail ("parsing " ++ name ++ " failed, cannot unpack array of length " ++ show (length xs) ++ " into a tuple of length " ++ show n)

instance (ToJSONKey k, ToJSON v) => ToJSON (Map k v) where
  toJSON = Object . objectFromList . map (\(k, v) -> (toJSONKey k, toJSON v)) . Map.toAscList
  toEncoding = dict toJSONKey toEncoding Map.foldrWithKey

instance (Ord k, FromJSONKey k, FromJSON v) => FromJSON (Map k v) where
  parseJSON = withObject "Map" $ \o ->
    Map.fromList <$> traverse (\(k, v) -> (,) <$> fromJSONKey k <*> parseJSON v <?> Key k) (objectToList o)

instance ToJSON Number where
  toJSON = Number
  toEncoding = numberEnc

instance FromJSON Number where parseJSON = withNumber "Number" pure

instance ToJSON Double where
  toJSON = realToJSON
  toEncoding = doubleEnc

instance ToJSON Float where
  toJSON = realToJSON
  toEncoding = floatEnc

realToJSON :: (RealFloat a) => a -> Value
realToJSON d
  | isNaN d = Null
  | isInfinite d = String (if d > 0 then "+inf" else "-inf")
  | otherwise = Number (fromDouble d)

instance FromJSON Double where parseJSON = parseReal "Double"

instance FromJSON Float where parseJSON = parseReal "Float"

parseReal :: (RealFloat a) => String -> Value -> Parser a
parseReal name = \case
  Number n -> pure (toRealFloatNumber n)
  Null -> pure (0 / 0)
  String "-inf" -> pure (-1 / 0)
  String "+inf" -> pure (1 / 0)
  v -> mismatch name "Number" v
{-# INLINE parseReal #-}

instance ToJSON Integer where
  toJSON i = Number (Decimal i 0)
  toEncoding = integerEnc

instance ToJSON Natural where
  toJSON = toJSON . toInteger
  toEncoding = integerEnc . toInteger

instance FromJSON Integer where parseJSON = parseInteger "Integer"

instance FromJSON Natural where
  parseJSON v =
    parseInteger "Natural" v >>= \i ->
      if i < 0 then fail ("parsing Natural failed, unexpected negative number " ++ show i) else pure (fromInteger i)

parseInteger :: String -> Value -> Parser Integer
parseInteger name = withNumber name $ \n -> case integerOf 1024 n of
  Just i -> pure i
  Nothing
    | base10Exponent n > 1024 -> fail ("parsing " ++ name ++ " failed, found a number with exponent " ++ show (base10Exponent n) ++ ", but it must not be greater than 1024")
    | otherwise -> fail ("parsing " ++ name ++ " failed, unexpected floating number " ++ show n)

parseBounded :: (Integral i, Bounded i) => String -> Value -> Parser i
parseBounded name = withNumber name $ \n -> case toBoundedInteger n of
  Just i -> pure i
  Nothing -> outOfRange name n
{-# INLINE parseBounded #-}

outOfRange :: String -> Number -> Parser a
outOfRange name n = fail ("parsing " ++ name ++ " failed, value is either floating or will cause over or underflow " ++ show n)
{-# NOINLINE outOfRange #-}

whole :: (Integral i) => i -> Value
whole i = Number (Decimal (toInteger i) 0)
{-# INLINE whole #-}

instance ToJSON Int where
  toJSON = whole
  toEncoding = int

instance FromJSON Int where parseJSON = parseBounded "Int"

instance ToJSON Int8 where
  toJSON = whole
  toEncoding = int8

instance FromJSON Int8 where parseJSON = parseBounded "Int8"

instance ToJSON Int16 where
  toJSON = whole
  toEncoding = int16

instance FromJSON Int16 where parseJSON = parseBounded "Int16"

instance ToJSON Int32 where
  toJSON = whole
  toEncoding = int32

instance FromJSON Int32 where parseJSON = parseBounded "Int32"

instance ToJSON Int64 where
  toJSON = whole
  toEncoding = int64

instance FromJSON Int64 where parseJSON = parseBounded "Int64"

instance ToJSON Word where
  toJSON = whole
  toEncoding = word

instance FromJSON Word where parseJSON = parseBounded "Word"

instance ToJSON Word8 where
  toJSON = whole
  toEncoding = word8

instance FromJSON Word8 where parseJSON = parseBounded "Word8"

instance ToJSON Word16 where
  toJSON = whole
  toEncoding = word16

instance FromJSON Word16 where parseJSON = parseBounded "Word16"

instance ToJSON Word32 where
  toJSON = whole
  toEncoding = word32

instance FromJSON Word32 where parseJSON = parseBounded "Word32"

instance ToJSON Word64 where
  toJSON = whole
  toEncoding = word64

instance FromJSON Word64 where parseJSON = parseBounded "Word64"
