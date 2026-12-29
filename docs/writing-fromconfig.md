---
id: writing-fromconfig
title: Writing FromConfig instances
---

An instance of `FromConfig` describes which keys a type needs. Conferer uses that same description
to read the values and to list the keys, so they can't get out of sync.

## Records

Use `Generic`, and optionally describe the fields:

```haskell
data AppConfig = AppConfig
  { appConfigPort :: Int
  , appConfigSeed :: Int
  } deriving (Generic)

instance FromConfig AppConfig where
  fieldDocs =
    [ doc @"appConfigPort" "Port for the http server"
    , doc @"appConfigSeed" "Seed for the random generator"
    ]
```

It needs the extensions `DataKinds` and `TypeApplications`.

## Single values

```haskell
instance FromConfig Color where
  fromConfig = fetchFromConfigWith $ \case
    "red" -> Just Red
    "blue" -> Just Blue
    _ -> Nothing
```

## By hand

`Fetch` is `Applicative`, so using `ApplicativeDo`:

```haskell
instance FromConfig Server where
  fromConfig = withDefaults (\Server{..} -> [("host", toDyn host), ("port", toDyn port)]) $ do
    host <- field "host" "Where to listen"
    port <- field "port" "Port to listen on"
    pure Server{..}
```

There is no `Monad` instance because the keys must be known without reading any value. Instead use:

* `derivingFrom` when a key has the defaults for others, like a `url` for the `host` and `port`
* `oneOf` when a key decides which other keys are needed
* `secretField` instead of `field` when the default may be a secret, so it's never shown
* `opaque` for anything else, but conferer won't know which keys it uses

## Optional values

A `Maybe` is `Nothing` when none of its keys are set. If only some of them are and a required one is
missing it's an error. Defaults don't count as set.
