{-# LANGUAGE ImportQualifiedPost #-}

-- |
-- Module      : Data.Bytewise.Json.Key
-- Description : The name of a field, a 'Text'
--
-- To be imported qualified. A name is a 'Text' and no type of its own.
module Data.Bytewise.Json.Key (Key, fromText, toText, fromString, toString) where

import Data.Bytewise.Json.Internal (Key)
import Data.Text (Text)
import Data.Text qualified as T

fromText :: Text -> Key
fromText = id

toText :: Key -> Text
toText = id

fromString :: String -> Key
fromString = T.pack

toString :: Key -> String
toString = T.unpack
