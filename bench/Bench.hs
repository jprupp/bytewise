{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE TypeApplications #-}

-- | bytewise against persist 1.0, on the same values and the same bytes.
module Main (main) where

import Control.Monad (replicateM)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Bytewise qualified as W
import Data.Persist qualified as P
import Data.Word (Word32, Word64, Word8)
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

-- | A value shaped like a transaction: lists of records, each with a
-- hash and a script of a length given in front.
data In = In !ByteString !ByteString !Word32

data Tx = Tx !Word32 ![In] ![(Word64, ByteString)] !Word32

instance W.Serial In where
  put (In h s q) = W.putByteString h *> wScript s *> W.putLE q
  get = In <$> W.getByteString 32 <*> (W.get @Word8 >>= W.getByteString . fromIntegral) <*> W.getLE

instance P.Persist In where
  put (In h s q) = P.putByteString h *> pScript s *> P.putLE q
  get = In <$> P.getByteString 32 <*> (P.get @Word8 >>= P.getByteString . fromIntegral) <*> P.getLE

wScript :: ByteString -> W.Put ()
wScript s = W.put @Word8 (fromIntegral (B.length s)) *> W.putByteString s

pScript :: ByteString -> P.Put ()
pScript s = P.put @Word8 (fromIntegral (B.length s)) *> P.putByteString s

wList :: (a -> W.Put ()) -> [a] -> W.Put ()
wList f xs = W.put @Word8 (fromIntegral (length xs)) *> mapM_ f xs

pList :: (a -> P.Put ()) -> [a] -> P.Put ()
pList f xs = P.put @Word8 (fromIntegral (length xs)) *> mapM_ f xs

wGetList :: W.Get a -> W.Get [a]
wGetList g = W.get @Word8 >>= \n -> replicateM (fromIntegral n) g

pGetList :: P.Get a -> P.Get [a]
pGetList g = P.get @Word8 >>= \n -> replicateM (fromIntegral n) g

instance W.Serial Tx where
  put (Tx v i o l) = W.putLE v *> wList W.put i *> wList (\(a, s) -> W.putLE a *> wScript s) o *> W.putLE l
  get = Tx <$> W.getLE <*> wGetList W.get <*> wGetList ((,) <$> W.getLE <*> (W.get @Word8 >>= W.getByteString . fromIntegral)) <*> W.getLE

instance P.Persist Tx where
  put (Tx v i o l) = P.putLE v *> pList P.put i *> pList (\(a, s) -> P.putLE a *> pScript s) o *> P.putLE l
  get = Tx <$> P.getLE <*> pGetList P.get <*> pGetList ((,) <$> P.getLE <*> (P.get @Word8 >>= P.getByteString . fromIntegral)) <*> P.getLE

tx :: Tx
tx = Tx 2 [In (B.replicate 32 i) (B.replicate 107 0x51) 0xffffffff | i <- [1, 2]] [(5000, B.replicate 25 0x76), (6000, B.replicate 22 0x00)] 0

txSum :: Tx -> Int
txSum (Tx v i o l) = fromIntegral v + sum [B.length h + B.length s + fromIntegral q | In h s q <- i] + sum [fromIntegral a + B.length s | (a, s) <- o] + fromIntegral l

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
          bench "100 Entry bytewise" $ nf W.encode entries,
          bench "100 Entry runPut mapM_ persist" $ nf (P.runPut . mapM_ P.put) entries,
          bench "100 Entry runPut mapM_ bytewise" $ nf (W.runPut . mapM_ W.put) entries,
          bench "100 Entry runPutSized mapM_ bytewise" $ nf (W.runPutSized 5300 . mapM_ W.put) entries,
          bench "100 Entry putSize bytewise" $ nf (W.putSize . mapM_ W.put) entries,
          bench "Tx persist" $ nf P.encode tx,
          bench "Tx bytewise" $ nf W.encode tx
        ],
      bgroup
        "decode"
        [ bench "Word32 persist" $ nf (P.decode :: ByteString -> Either String Word32) (P.encode word),
          bench "Word32 bytewise" $ nf (W.decode :: ByteString -> Either String Word32) (W.encode word),
          bench "Entry persist" $ whnf (either error ok . P.decode) (P.encode entry),
          bench "Entry bytewise" $ whnf (either error ok . W.decode) (W.encode entry),
          bench "100 Entry persist" $ nf (either error (map ok) . P.decode) (P.encode entries),
          bench "100 Entry bytewise" $ nf (either error (map ok) . W.decode) (W.encode entries),
          bench "Tx persist" $ nf (either error txSum . P.decode) (P.encode tx),
          bench "Tx bytewise" $ nf (either error txSum . W.decode) (W.encode tx)
        ]
    ]
  where
    ok (Entry k h v s) = fromIntegral k + fromIntegral h + v + fromIntegral (B.length s) :: Word64
