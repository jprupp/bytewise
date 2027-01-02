# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/)
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## [Unreleased]

## [0.1.0] - 2026-12-31

### Added

- `Data.Bytewise`: the class `Serial` (`put`, `get`, `byteSize`), writers of exact
  size (`Put`, `runPut`, `encode`, `putInto`), a pure reader over strict byte strings
  (`Get`, `runGet`, `decode`) whose failures are values, numbers of a fixed
  width in either byte order (`Fixed`), and the instances of the types of
  `base` and `bytestring`, which write the bytes of `persist` 1.0.
- `getListOf`: a counted list whose loop is inlined where it is used, so
  each element is read by a direct call.
- `putListOf`, `putMaybeOf` and `getMaybeOf`: a list and an optional value
  whose content is written and read with the functions given.
- `Data.Bytewise.Json`: JSON with the names, the classes and the output of
  `aeson`, written straight to its bytes and read in one pass; its numbers are
  exact decimals of its own (`Number`), its arrays lists, and its names `Text`.
  `Data.Bytewise.Json.KeyMap` has the functions of an object, and `hex` and
  `hexReversed` write bytes and hashes in hex without a builder.
