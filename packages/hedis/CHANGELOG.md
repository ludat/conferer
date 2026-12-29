# Changelog
All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [PVP](https://pvp.haskell.org/).

## [Unreleased]

### Changed

* Update instance to the new `FromConfig`, so its keys can be explained
* Fixed that the defaults for `timeout` and `tlsParams` were ignored
* Improved errors when parsing the url
* Support hedis >= 0.16: `connectAddr` is built from the same `host` and `port`
  keys as before (`port` can still be a unix socket path), and the new fields
  `username`, `numStripes`, `poolLabel` and `hooks` are supported

## [v1.1.0.0] 2021-03-07

### Changed

* Update lib to match `conferer`

## [v1.0.0.0] 2020-12-29

First release

[Unreleased]: https://github.com/ludat/conferer/compare/conferer-hedis_v1.1.0.0...HEAD
[v1.1.0.0]: https://github.com/ludat/conferer/compare/conferer-hedis_v1.0.0.0...conferer-hedis_v1.1.0.0
[v1.0.0.0]: https://github.com/ludat/conferer/compare/v0.0.0.0...conferer-hedis_v1.0.0.0
