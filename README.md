# bytewise

A small binary serializer for Haskell: values written to bytes and read back,
with one class, `Serial`.

- **Writing** takes one piece of memory of exactly the size of the value and
  fills it in one pass. A type gives its `byteSize` as a formula, or the writer is
  run once to count its bytes.
- **Reading** walks a strict `ByteString` by its offset. It is pure: a failure
  is `Left` with a message and the byte where it happened, never an
  exception.
- **Byte order** is chosen per number: `putLE`, `putBE`, `getLE`, `getBE`.
  Keys of a sorted store, such as RocksDB, are written big-endian, so that
  they sort as the numbers do. The instances of the number types are
  little-endian; the type `BigEndian` gives a field the other order.
- **Lists and optional values** in a form of your own: `putListOf`, `getListOf`,
  `putMaybeOf` and `getMaybeOf` take the writer or reader of the content.

It depends only on `base` and `bytestring`. The instances of their types write
the same bytes as those of `persist` 1.0, so a program can move from
`persist` without changing data it has stored.

## Example

```haskell
import Data.Bytewise
import Data.Word (Word32, Word64)

data Entry = Entry Word32 Word64

instance Serial Entry where
  put (Entry height value) = putBE height >> putLE value
  get = Entry <$> getBE <*> getLE
  byteSize _ = 12

-- encode (Entry 7 1000) is 12 bytes; decode reads it back
```

## JSON

`Data.Bytewise.Json` writes and reads JSON with the names and the output of
`aeson`: `ToJSON`, `FromJSON`, `withObject`, `(.:)`, `pairs`, `encode`,
`eitherDecode`. A program moves to it by its imports, except for code that is
derived by generics, and code that uses `Scientific` or `Vector`: a number is
a `Number`, an exact decimal, and an array is a list.

## When not to use it

The input of a reader is one strict `ByteString`: there is no incremental
reading of a stream. Read a stream in pieces of known length, or use a
streaming parser.

## Development

The `stack.yaml` and the Nix flake that build this package are in
[jprupp/haskoin](https://github.com/jprupp/haskoin), which has every package of the
project as a submodule, this one in `repos/bytewise`. In a clone of it:

```sh
stack test bytewise                                       # build and test with Stack
nix build '.?submodules=1#bytewise'                       # the library
nix build '.?submodules=1#checks.x86_64-linux.bytewise'   # the same, with its tests run in Nix's sandbox
nix develop '.?submodules=1#bytewise'                     # a shell with GHC and the dependencies
```
