# Changelog
All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [PVP](https://pvp.haskell.org/).

## [Unreleased]

* Added support for new field `settingsUnsafeClose` (warp >= 3.4.21)
* Update instance to the new `FromConfig`, so its keys can be explained
* Added support for new fields `settingsServerState` and `settingsOnConnectionException` (warp >= 3.4.13 / 3.4.16)
* Added support for new field `settingsConnectionsCounter`
* Added support for new field `settingsMaxBuilderResponseBufferSize` and `settingsAccept`

## [v1.1.0.0] 2021-03-07

### Changed

* Update lib to match `conferer`

## [v1.0.0.0] 2020-12-29

First release

[Unreleased]: https://github.com/ludat/conferer/compare/conferer-warp_v1.1.0.0...HEAD
[v1.1.0.0]: https://github.com/ludat/conferer/compare/conferer-warp_v1.0.0.0...conferer-warp_v1.1.0.0
[v1.0.0.0]: https://github.com/ludat/conferer/compare/v0.0.0.0...conferer-warp_v1.0.0.0
