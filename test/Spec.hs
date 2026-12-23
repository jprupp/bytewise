{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Main (main) where

import Control.Exception (ErrorCall, evaluate)
import Control.Monad (replicateM)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import Data.ByteString.Short qualified as SBS
import Data.Bytewise
import Data.Either (isLeft)
import Data.Int (Int16, Int32, Int64, Int8)
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Persist qualified as P
import Data.Proxy (Proxy (..))
import Data.Typeable (Typeable, typeRep)
import Data.Word (Word16, Word32, Word64, Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray, pokeArray)
import JsonSpec qualified
import Numeric.Natural (Natural)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

main :: IO ()
main = hspec $ do
  JsonSpec.spec
  describe "the bytes of persist 1.0" $ do
    samePersist @Word8
    samePersist @Word16
    samePersist @Word32
    samePersist @Word64
    samePersist @Word
    samePersist @Int8
    samePersist @Int16
    samePersist @Int32
    samePersist @Int64
    samePersist @Int
    samePersist @Double
    samePersist @Float
    samePersist @()
    samePersist @Bool
    samePersist @Ordering
    samePersist @Char
    samePersist @Integer
    samePersist @(Maybe Word32)
    samePersist @(Either Word8 Int64)
    samePersist @(Word8, Word16)
    samePersist @(Word8, Bool, Int32)
    samePersist @(Word8, Bool, Int32, Char)
    samePersist @(Word8, Bool, Int32, Char, Word64)
    samePersist @[Word32]
    samePersist @[Maybe Char]
    samePersist @String
    samePersist @ByteString
    samePersist @L.ByteString
    samePersist @SBS.ShortByteString
    prop "Natural" $ \(NonNegative (n :: Integer)) ->
      let m = fromInteger n :: Natural in encode m `shouldBe` P.encode m
    prop "NonEmpty" $ \(x :: Word8) xs ->
      encode (x :| xs) `shouldBe` P.encode (x :| xs)
    prop "BigEndian" $ \(w :: Word32) ->
      encode (BigEndian w) `shouldBe` P.encode (P.BigEndian w)

  describe "round trips" $ do
    roundTrip @Word64
    roundTrip @Int16
    roundTrip @Integer
    roundTrip @Char
    roundTrip @Double
    roundTrip @(Maybe (Either Bool Word16))
    roundTrip @[(Int, ByteString)]
    roundTrip @L.ByteString
    roundTrip @SBS.ShortByteString
    roundTrip @(BigEndian Int32)
    roundTrip @(LittleEndian Word64)
    prop "a list of writers" $ \(ws :: [Word32]) (bs :: ByteString) ->
      runGet ((,) <$> mapM (const getBE) ws <*> getBytes (B.length bs)) (runPut (mapM_ putBE ws >> putByteString bs))
        `shouldBe` Right (ws, bs)

  describe "byte order" $ do
    it "writes little-endian by default" $
      B.unpack (encode (0x01020304 :: Word32)) `shouldBe` [4, 3, 2, 1]
    it "writes big-endian when asked" $ do
      B.unpack (runPut (putBE (0x0102030405060708 :: Word64))) `shouldBe` [1 .. 8]
      B.unpack (runPut (putBE (0x0102 :: Word16))) `shouldBe` [1, 2]
      B.unpack (runPut (putBE (-2 :: Int32))) `shouldBe` [255, 255, 255, 254]
    it "reads both orders" $ do
      runGet (getBE @Word32) (B.pack [1, 2, 3, 4]) `shouldBe` Right 0x01020304
      runGet (getLE @Word32) (B.pack [1, 2, 3, 4]) `shouldBe` Right 0x04030201
      runGet (getBE @Int16) (B.pack [255, 254]) `shouldBe` Right (-2)
    it "sorts big-endian keys as numbers" $ property $ \(a :: Word64) b ->
      compare (encode (BigEndian a)) (encode (BigEndian b)) `shouldBe` compare a b

  describe "sizes" $ do
    sizeIsLength @[Maybe Word16]
    sizeIsLength @(Either Char Integer)
    sizeIsLength @(ByteString, L.ByteString, SBS.ShortByteString)
    sizeIsLength @String
    prop "NonEmpty Int8" $ \(x :: Int8) xs -> byteSize (x :| xs) `shouldBe` B.length (runPut (put (x :| xs)))

  describe "failures" $ do
    it "says how many bytes were wanted and left" $
      decode @Word32 (B.pack [1, 2])
        `shouldBe` Left "Failed reading: not enough bytes, 4 wanted and 2 left (at byte 0)"
    it "gives the offset of a short input" $
      runGetFailure (getLE @Word16 >> getLE @Word64) (B.pack [1, 2, 3])
        `shouldBe` Left (Short {offset = 2, wanted = 8, left = 1})
    it "gives the message of fail, with its offset" $
      runGet (skip 3 >> fail "no good" :: Get ()) (B.pack [1, 2, 3])
        `shouldBe` Left "Failed reading: no good (at byte 3)"
    it "keeps the persist prefix of fail" $
      either ("Failed reading: no good" `isInfixOf`) (const False) (runGet (fail "no good" :: Get ()) B.empty)
        `shouldBe` True
    it "refuses a bad constructor number" $
      decode @Bool (B.pack [2]) `shouldBe` Left "Failed reading: constructor number 2 is not one (at byte 1)"
    it "refuses a list longer than its input" $
      decode @[Word8] (encode (5 :: Word64) <> B.pack [1, 2])
        `shouldBe` Left "Failed reading: not enough bytes, 1 wanted and 0 left (at byte 10)"
    it "refuses a negative length" $
      decode @ByteString (encode (-1 :: Int))
        `shouldBe` Left "Failed reading: negative length -1 (at byte 8)"
    it "leaves bytes over without an error" $
      decode @Word8 (B.pack [1, 2]) `shouldBe` Right 1
    it "refuses bytes over with eof" $
      runGet (getLE @Word8 <* eof) (B.pack [1, 2])
        `shouldBe` Left "Failed reading: 1 bytes left over (at byte 1)"

  describe "readers" $ do
    it "looks ahead without moving" $
      runGet ((,) <$> lookAhead (getLE @Word8) <*> getLE @Word16) (B.pack [1, 2])
        `shouldBe` Right (1, 0x0201)
    it "tries and stays put on failure" $
      runGet ((,) <$> tryGet (getLE @Word32) <*> getLE @Word16) (B.pack [1, 2])
        `shouldBe` Right (Nothing, 0x0201)
    it "isolates a piece, with offsets of the whole" $ do
      runGet (isolate 2 (getLE @Word16)) (B.pack [1, 2, 3]) `shouldBe` Right 0x0201
      runGetFailure (skip 1 >> isolate 2 (getLE @Word32)) (B.pack [0, 1, 2, 3, 4])
        `shouldBe` Left (Short {offset = 1, wanted = 4, left = 2})
    it "reads so many values with getListOf" $ do
      runGet (getListOf 2 (getLE @Word16)) (B.pack [1, 0, 2, 0, 3]) `shouldBe` Right [1, 2]
      runGet (getListOf 0 (getLE @Word16)) B.empty `shouldBe` Right []
      runGet (getListOf (-1) (getLE @Word16)) B.empty `shouldBe` Right []
      runGetFailure (getListOf 2 (getLE @Word16)) (B.pack [1, 0, 2])
        `shouldBe` Left (Short {offset = 2, wanted = 2, left = 1})
    it "writes a list with putListOf, with no count in front" $ do
      runPut (putListOf (putBE @Word16) [1, 2]) `shouldBe` B.pack [0, 1, 0, 2]
      runPut (putListOf (putBE @Word16) []) `shouldBe` B.empty
    it "writes and reads an optional value of any form" $ do
      runPut (putMaybeOf (putBE @Word16) (Just 1)) `shouldBe` B.pack [1, 0, 1]
      runPut (putMaybeOf (putBE @Word16) Nothing) `shouldBe` B.pack [0]
      runGet (getMaybeOf (getBE @Word16)) (B.pack [1, 0, 1]) `shouldBe` Right (Just 1)
      runGet (getMaybeOf (getBE @Word16)) (B.pack [0, 9]) `shouldBe` Right Nothing
    it "refuses an optional value whose first byte is not 0 or 1" $
      runGet (getMaybeOf (getBE @Word16)) (B.pack [2, 0, 1]) `shouldSatisfy` isLeft
    it "counts what is left" $
      runGet (skip 1 >> remaining) (B.pack [1, 2, 3]) `shouldBe` Right 2
    it "slices with getBytes and copies with getByteString" $ do
      runGet (getBytes 2) (B.pack [1, 2, 3]) `shouldBe` Right (B.pack [1, 2])
      runGet (skip 1 >> getByteString 2) (B.pack [1, 2, 3]) `shouldBe` Right (B.pack [2, 3])

  describe "writers" $ do
    it "puts into memory that holds the bytes" $ do
      r <- allocaBytes 4 $ \p -> do
        n <- putInto (putBE (0x01020304 :: Word32)) p 4
        bytes <- peekArray 4 p
        pure (n, bytes)
      r `shouldBe` (Just 4, [1, 2, 3, 4])
    it "puts nothing into memory too small" $ do
      n <- allocaBytes 2 $ \p -> putInto (putBE (1 :: Word32)) p 2
      n `shouldBe` Nothing
    it "writes nothing past the memory given" $ do
      r <- allocaBytes 6 $ \p -> do
        pokeArray p [0, 0, 0, 0, 0, 9]
        n <- putInto (putBE (0x01020304 :: Word32) >> putBE (0x0506 :: Word16)) p 5
        bytes <- peekArray 6 p
        pure (n, bytes)
      r `shouldBe` (Nothing, [1, 2, 3, 4, 0, 9])
    it "refuses a writer that writes more than its size" $
      evaluate (runPutSized 2 (putBE (1 :: Word32))) `shouldThrow` (\(_ :: ErrorCall) -> True)
    it "refuses a writer that writes less than its size" $
      evaluate (runPutSized 6 (putBE (1 :: Word32))) `shouldThrow` (\(_ :: ErrorCall) -> True)
    it "counts the bytes of a writer" $
      putSize (put (B.pack [1, 2, 3]) >> putLE (1 :: Word16)) `shouldBe` 13

-- | The bytes of a type are those of persist.
samePersist :: forall a. (Typeable a, Arbitrary a, Show a, Serial a, P.Persist a) => Spec
samePersist = prop (show (typeRep (Proxy @a))) $ \(x :: a) -> encode x `shouldBe` P.encode x

roundTrip :: forall a. (Typeable a, Arbitrary a, Show a, Eq a, Serial a) => Spec
roundTrip = prop (show (typeRep (Proxy @a))) $ \(x :: a) -> decode (encode x) `shouldBe` Right x

sizeIsLength :: forall a. (Typeable a, Arbitrary a, Show a, Serial a) => Spec
sizeIsLength = prop (show (typeRep (Proxy @a))) $ \(x :: a) ->
  byteSize x `shouldBe` B.length (runPut (put x))

instance Arbitrary ByteString where
  arbitrary = B.pack <$> arbitrary

instance Arbitrary L.ByteString where
  arbitrary = L.fromChunks <$> (choose (0, 3) >>= flip replicateM arbitrary)

instance Arbitrary SBS.ShortByteString where
  arbitrary = SBS.pack <$> arbitrary

instance (Arbitrary a) => Arbitrary (BigEndian a) where
  arbitrary = BigEndian <$> arbitrary

instance (Arbitrary a) => Arbitrary (LittleEndian a) where
  arbitrary = LittleEndian <$> arbitrary
