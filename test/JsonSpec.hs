{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module JsonSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Builder (byteString, byteStringHex, toLazyByteString)
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as L
import Data.ByteString.Short (toShort)
import Data.Bytewise.Json
import Data.Bytewise.Json.KeyMap qualified as KeyMap
import Data.Char (ord)
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Word (Word8)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck
import Text.Printf (printf)

spec :: Spec
spec = describe "JSON" $ do
  it "reads these documents, and writes them as aeson does" $
    [(i, encodeStrict <$> value' i) | (i, _) <- accepted] `shouldBe` [(i, Right o) | (i, o) <- accepted]
  it "refuses what is not JSON" $
    filter (not . isLeft . value') refused `shouldBe` []
  prop "a value is read back" $ \v -> eitherDecode (encode (v :: Value)) === Right v
  prop "a document cut short is refused" $ \v ->
    let b = encodeStrict [v :: Value] in conjoin [isLeft (value' (B8.take n b)) | n <- [0 .. min 200 (B8.length b - 1)]]
  -- the lengths go past the end of the first buffers
  prop "a text of any length has the escapes it needs and no other" . forAll someText $ \t ->
    L.toStrict (encode [t, t]) === T.encodeUtf8 ("[" <> plainly t <> "," <> plainly t <> "]")
  prop "raw bytes keep their place" $ \n m ->
    let b k = B8.replicate (k `mod` 9000) '1'
     in encodingToStrictByteString (unsafeToEncoding (byteString (b n)) <> unsafeBytes (b m) <> int 7) === b n <> b m <> "7"
  prop "bytes in hex" $ \w n ->
    let b = B.pack (take (n `mod` 5000) (cycle (0 : 255 : w)))
        plain x = "\"" <> L.toStrict (toLazyByteString (byteStringHex x)) <> "\""
     in encodingToStrictByteString (hex b <> hexReversed (toShort b)) === plain b <> plain (B.reverse b)
  prop "whole and floating numbers" $ \i d ->
    let whole = (i * 1234567890123 :: Integer, d :: Double)
        ends = (minBound :: Int, maxBound :: Word)
     in decode (encode (whole, ends)) === Just (whole, ends)
  it "refuses numbers out of the range, and computes out no huge exponent" $ do
    (eitherDecodeStrict "256" :: Either String Word8) `shouldBe` Left "Error in $: parsing Word8 failed, value is either floating or will cause over or underflow 256.0"
    (decodeStrict "2.55e2" :: Maybe Word8) `shouldBe` Just 255
    (decodeStrict "1e1000000000" :: Maybe Int) `shouldBe` Nothing
    (decodeStrict "1e1000000000" :: Maybe Integer) `shouldBe` Nothing
    (decodeStrict "0e1000000000" :: Maybe Integer) `shouldBe` Nothing
    (decodeStrict "[1e1000000000,-1e1000000000,1e-1000000000]" :: Maybe [Double]) `shouldBe` Just [1 / 0, -1 / 0, 0]
  it "tells the place of a failure" $
    (eitherDecodeStrict "[[1],[2,\"x\"]]" :: Either String [[Int]]) `shouldBe` Left "Error in $[1][1]: parsing Int failed, expected Number, but encountered String"
  prop "a field is found in an object of any size" $ \n ->
    let names = [T.pack (show ((i * 7919) `mod` 1009)) | i <- [1 .. n `mod` 100 :: Int]]
        o = KeyMap.fromList [(k, String k) | k <- names]
     in map (`KeyMap.lookup` o) names === map (Just . String) names .&&. KeyMap.lookup "none" o === Nothing
  where
    value' = eitherDecodeStrict :: ByteString -> Either String Value

accepted :: [(ByteString, ByteString)]
accepted =
  [ (" null ", "null"),
    ("[true,false , null]", "[true,false,null]"),
    ("{}", "{}"),
    ("[ ]", "[]"),
    ("{\"b\":1,\"a\":2}", "{\"a\":2,\"b\":1}"),
    ("{\"a\":1,\"b\":2,\"a\":3}", "{\"a\":1,\"b\":2}"),
    ("0", "0"),
    ("-0", "0"),
    ("1.50", "1.5"),
    ("100e-2", "1.0"),
    ("1e3", "1000"),
    ("0.05", "5.0e-2"),
    ("0.1", "0.1"),
    ("1234567.5", "1234567.5"),
    ("12345678.5", "1.23456785e7"),
    ("123456789012345678901234567890", "123456789012345678901234567890"),
    ("0.00000000000000000000000012", "1.2e-25"),
    ("\"\\u00e9\\ud83d\\ude00\\/\\b\"", "\"\195\169\240\159\152\128/\\u0008\""),
    ("\"\195\169\"", "\"\195\169\"")
  ]

refused :: [ByteString]
refused =
  ["", " ", "nul", "nulll", "01", "-", "-01", "1.", ".5", "1e", "1e+", "+1", "[1,]", "[1 2]", "[", "{\"a\"}", "{\"a\":1,}", "{a:1}", "1 2", "1\0"]
    <> ["\"", "\"\\\"", "\"\\x\"", "\"\\u12\"", "\"\\ud800\"", "\"\\udc00\"", "\"\\ud800\\u0041\"", "\"\n\"", "\"\255\"", "\"\237\160\128\"", "\"\195\"", "\"\\n\255\""]

-- | A text as the simplest writer has it.
plainly :: Text -> Text
plainly t = "\"" <> T.concatMap one t <> "\""
  where
    one = \c -> case c of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      _
        | c < ' ' -> T.pack (printf "\\u%04x" (ord c))
        | otherwise -> T.singleton c

someText :: Gen Text
someText = do
  n <- oneof [choose (0, 40), choose (900, 1100), choose (3900, 9000)]
  bare <- elements [True, False]
  let char = if bare then elements "abc\233" else frequency [(20, elements "xyz"), (1, elements "\"\\\n\r\t\1\31\DEL\233\128512")]
  T.pack <$> vectorOf n char

instance Arbitrary Value where
  arbitrary = sized go
    where
      go n
        | n <= 1 = oneof leaves
        | otherwise = oneof (leaves <> [Array <$> few (go (n `div` 4)), object <$> few ((,) <$> small <*> go (n `div` 4))])
      few g = choose (0, 6) >>= (`vectorOf` g)
      small = T.pack <$> (choose (0, 9) >>= (`vectorOf` arbitraryUnicodeChar'))
      arbitraryUnicodeChar' = frequency [(9, choose ('a', 'c')), (1, elements "\"\\\n\233\8364\128512")]
      leaves =
        [ pure Null,
          Bool <$> arbitrary,
          String <$> small,
          Number <$> (decimal <$> ((*) <$> arbitrary <*> elements [1, 99999999999999999999]) <*> choose (-40, 40))
        ]
