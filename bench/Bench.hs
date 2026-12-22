{-# LANGUAGE ImportQualifiedPost #-}

-- | bytewise against persist 1.0, on the same values and the same bytes.
module Main (main) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Bytewise qualified as W
import Data.Persist qualified as P
import Data.Word (Word32, Word64)
import Test.Tasty.Bench

-- | A value shaped like a small record of a database: a key, a height, an
-- amount and a script.
data Entry = Entry !Word64 !Word32 !Word64 !ByteString

instance W.Serial Entry where
  put (Entry k h v s) = W.putBE k *> W.putBE h *> W.putLE v *> W.put s
  get = Entry <$> W.getBE <*> W.getBE <*> W.getLE <*> W.get
  byteSize (Entry _ _ _ s) = 28 + B.length s

instance P.Persist Entry where
  put (Entry k h v s) = P.putBE k *> P.putBE h *> P.putLE v *> P.put s
  get = Entry <$> P.getBE <*> P.getBE <*> P.getLE <*> P.get

entry :: Entry
entry = Entry 7 800000 5000000000 (B.replicate 25 0x76)

entries :: [Entry]
entries = replicate 100 entry

word :: Word32
word = 0xdeadbeef

main :: IO ()
main =
  defaultMain
    [ bgroup
        "encode"
        [ bench "Word32 persist" $ nf P.encode word,
          bench "Word32 bytewise" $ nf W.encode word,
          bench "Entry persist" $ nf P.encode entry,
          bench "Entry bytewise" $ nf W.encode entry,
          bench "100 Entry persist" $ nf P.encode entries,
          bench "100 Entry bytewise" $ nf W.encode entries
        ],
      bgroup
        "decode"
        [ bench "Word32 persist" $ nf (P.decode :: ByteString -> Either String Word32) (P.encode word),
          bench "Word32 bytewise" $ nf (W.decode :: ByteString -> Either String Word32) (W.encode word),
          bench "Entry persist" $ whnf (either error ok . P.decode) (P.encode entry),
          bench "Entry bytewise" $ whnf (either error ok . W.decode) (W.encode entry),
          bench "100 Entry persist" $ nf (either error (map ok) . P.decode) (P.encode entries),
          bench "100 Entry bytewise" $ nf (either error (map ok) . W.decode) (W.encode entries)
        ]
    ]
  where
    ok (Entry k h v s) = fromIntegral k + fromIntegral h + v + fromIntegral (B.length s) :: Word64
