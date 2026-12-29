# Changelog
All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [PVP](https://pvp.haskell.org/).

## [Unreleased]

### Added

* Added snapshot tests for exception messages and source explanations to ensure consistent user-facing feedback
* Added new functions `getKeyFromSources` and `getKeyFromDefaults`
* Change structure of `KeyLookupResult` to keep invariants of `getKeyFromSources` `getKeyFromDefaults`
* Added `asTopLevel` to display pretty errors and use `exitFailure` upon errors
* Fake `Show` and `Eq` instances for `Config`
* Reasonable implementations for the new `explain*` function on `Source` for the default sources
* `TestSource` which is like `InMemorySource` but throws when asking to explain keys (should be only
  used for testing)
* `Generic` based instance of `FromConfig` now also strips `_` and `_constructorName`
* expose `mkKeyFragment`, `isKeyCharacter` and `mkKeyCharacter` and rename `isValidKeyFragment` to
  `isKeyFragment` for consistency
* Added `NotUserConfigurable` newtype to wrap non `FromConfig` types and ease the implementation of
  `FromConfig` instances
* Added `Fetch`, a description of what has to be read to build a value. `describeKeys` lists its
  keys without needing a `Config` and `runFetch` reads them, returning every problem and where each
  value came from
* Added `field`, `fieldWithDefault`, `secretField`, `internalField`, `withDefaults`, `derivingFrom`, `oneOf` and `opaque` to write
  `FromConfig` instances
* Added `fieldDocs` to `FromConfig` to describe the fields of a record. Using a field that doesn't
  exist is a compile error
* Added `fetchResult`, like `fetchFromConfig` but it returns every problem instead of throwing
* Added `fetchOrExplain`, same as `fetch` but the user can run the program with `explain`,
  `explain some.key` or `check` to know which keys there are and where their values come from
* Added `declare`, `declareSubtree` and `fetchDeclared` for keys used outside of the main type
* Added `lint` to find undocumented or duplicated keys on tests

### Removed

* Removed `fetchFromDefaults` and `fetchRequiredFromDefaults` in favor of `getKeyFromDefaults`
* Removed `FromConfig a` instance to be more explicit when a type doesn't implement `FromConfig`

### Changed

* **Breaking** `fromConfig` is now a `Fetch a` instead of a `Key -> Config -> IO a`. Instances that
  use `Generic` or `fetchFromConfigWith` don't change, for the rest wrap the old function using
  `opaque`
* **Breaking** `SourceCreator` is now a `Fetch (IO Source)`, so the keys that configure sources can
  be explained as well. For the ones that ignore the config use `pure` and for the rest wrap the old
  function using `opaqueSource`
* **Breaking** Replaced `getFilePathFromEnv` with `fileFromEnv`
* **Breaking** `fetchFromConfigWith`, `fetchFromConfigByRead` and `fetchFromConfigByIsString` return
  a `Fetch`
* **Breaking** The keys that configure conferer are now inside of `conferer`: `env` is
  `conferer.env` and `config.file` is `conferer.config.file`. The old names still work but print a
  warning
* **Breaking** Asking for a config file that doesn't exist is an error, before it was ignored. The
  default file (`config/{env}.properties`) may still not exist
* **Breaking** A `Maybe` fails if only some of its required keys are set, before it was `Nothing`.
  Also it's always `Nothing` when nothing inside of it is set
* `fetch` reports every problem instead of only the first one
* Errors are printed to stderr
* `listSubkeys` now ignores the defaults (since without a type parameter we can't guarantee that a value
    will always be found)
* `FoundInSources` now contains the index of the source it was found on
* `FromConfig` instances:
  - `File` throw with a `File` type on root key instead of string on every subkey (to improve error messages)
  - `List` now throws more specific errors (like `String` on `keys` instead of `[a]` on `.`) to
    report more actionable errors
  - `Bool` now accepts more values as true: `t`, `y`, `yes`, `1` and as false: `f`, `n`, `no`, `0`
* Moved exceptions related code from `FromConfig/Internal.hs` to `FromConfig/Internal/Types.hs`
* `explainSettedKey` and `explainMissingKey` to the `Source` typeclass to give better explanations
  of missing keys and setted keys
* `NullSource` and `InMemorySource` now accept one or more functions to implement the explain
  function from `Source`

## [v1.1.0.0] - 2021-03-01

### Changed

* Rename `fromFilePath` to `fromFilePath'`.
* Define a new `fromFilePath` whose type is `FilePath -> SourceCreator` instaed of `FilePath -> IO Source`.
* (Internal) Remove the mismatched type exception since it's not actionable by the user
* (Internal) Use a list for default values so that many different defaults are available,
  possible point of extension in the future.
* Constraint valid key names to lowercase ascii and numbers (previously some non ascii characters were allowed)

### Added

* `isValidKeyFragment` and `isKeyCharacter` to validate `Key`s
* Added an overriding method based on type and key (details in the docs)

## [v1.0.0.1] - 2021-01-17

### Fixed

* In the `File`'s `FromConfig` instance, if the default is present and it's type
is `File`, it throws, which doesn't follow the rest of the library.

### Added

* Add `mkConfig'` which allows creating a config by passing a list of defaults and
a list of source creators.
* Add `addSources`, which allows to add several sources to a config.
* Define the type `Defaults`, which is a list of associations from `Key` to
`Dynamic`.

## [v1.0.0.0] - 2020-12-29

First release

[Unreleased]: https://github.com/ludat/conferer/compare/conferer_v1.1.0.0...HEAD
[v1.1.0.0]: https://github.com/ludat/conferer/releases/tag/conferer_v1.0.0.1...conferer_v1.1.0.0
[v1.0.0.1]: https://github.com/ludat/conferer/releases/tag/conferer_v1.0.0.0...conferer_v1.0.0.1
[v1.0.0.0]: https://github.com/ludat/conferer/releases/tag/v0.0.0.0...conferer_v1.0.0.0
