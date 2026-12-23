{-# LANGUAGE ImportQualifiedPost #-}

-- |
-- Module      : Data.Bytewise.Json.KeyMap
-- Description : The functions of an object
--
-- To be imported qualified. An object is a sorted array: a lookup is quick, and
-- a change makes the whole object again.
module Data.Bytewise.Json.KeyMap
  ( KeyMap,
    empty,
    null,
    size,
    singleton,
    member,
    lookup,
    (!?),
    findWithDefault,
    insert,
    insertWith,
    delete,
    alter,
    adjust,
    union,
    unions,
    difference,
    map,
    mapWithKey,
    mapMaybe,
    filter,
    filterWithKey,
    foldr,
    foldrWithKey,
    traverseWithKey,
    keys,
    elems,
    fromList,
    fromListWith,
    toList,
    toAscList,
  )
where

import Data.Bytewise.Json.Internal
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Prelude hiding (filter, foldr, lookup, map, null)

type KeyMap = Object

empty :: Object
empty = objectEmpty

null :: Object -> Bool
null o = objectSize o == 0

size :: Object -> Int
size = objectSize

singleton :: Key -> Value -> Object
singleton k v = objectFromList [(k, v)]

member :: Key -> Object -> Bool
member k = Maybe.isJust . objectLookup k

lookup :: Key -> Object -> Maybe Value
lookup = objectLookup

(!?) :: Object -> Key -> Maybe Value
(!?) = flip objectLookup

findWithDefault :: Value -> Key -> Object -> Value
findWithDefault v k = Maybe.fromMaybe v . objectLookup k

insert :: Key -> Value -> Object -> Object
insert k v o = objectFromList (objectToList o ++ [(k, v)])

-- | The function is given the new value first.
insertWith :: (Value -> Value -> Value) -> Key -> Value -> Object -> Object
insertWith f k v = alter (Just . maybe v (f v)) k

delete :: Key -> Object -> Object
delete k = filterWithKey (\k' _ -> k' /= k)

alter :: (Maybe Value -> Maybe Value) -> Key -> Object -> Object
alter f k o = maybe (delete k o) (\v -> insert k v o) (f (objectLookup k o))

adjust :: (Value -> Value) -> Key -> Object -> Object
adjust f = alter (fmap f)

-- | Of two equal names that of the first object counts.
union :: Object -> Object -> Object
union = (<>)

unions :: [Object] -> Object
unions = mconcat

difference :: Object -> Object -> Object
difference a b = filterWithKey (\k _ -> not (member k b)) a

map :: (Value -> Value) -> Object -> Object
map f = mapWithKey (const f)

mapWithKey :: (Key -> Value -> Value) -> Object -> Object
mapWithKey f o = objectFromList [(k, f k v) | (k, v) <- objectToList o]

mapMaybe :: (Value -> Maybe Value) -> Object -> Object
mapMaybe f o = objectFromList [(k, v') | (k, v) <- objectToList o, Just v' <- [f v]]

filter :: (Value -> Bool) -> Object -> Object
filter f = filterWithKey (const f)

filterWithKey :: (Key -> Value -> Bool) -> Object -> Object
filterWithKey f = objectFromList . List.filter (uncurry f) . objectToList

foldr :: (Value -> b -> b) -> b -> Object -> b
foldr f = foldrWithKey (const f)

foldrWithKey :: (Key -> Value -> b -> b) -> b -> Object -> b
foldrWithKey f z = List.foldr (uncurry f) z . objectToList

traverseWithKey :: (Applicative f) => (Key -> Value -> f Value) -> Object -> f Object
traverseWithKey f o = objectFromList <$> traverse (\(k, v) -> (,) k <$> f k v) (objectToList o)

keys :: Object -> [Key]
keys = List.map fst . objectToList

elems :: Object -> [Value]
elems = List.map snd . objectToList

-- | Of two equal names the later one counts.
fromList :: [(Key, Value)] -> Object
fromList = objectFromList

fromListWith :: (Value -> Value -> Value) -> [(Key, Value)] -> Object
fromListWith f = List.foldl' (\o (k, v) -> insertWith f k v o) objectEmpty

-- | In the order of the names.
toList :: Object -> [(Key, Value)]
toList = objectToList

toAscList :: Object -> [(Key, Value)]
toAscList = objectToList
