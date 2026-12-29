---
id: explain
title: Explaining the configuration
---

Using `fetchOrExplain` instead of `fetch` allows the user to ask the program about its configuration:

```haskell
main = do
  config <- Conferer.mkConfig "awesomeapp"
  appConfig <- Conferer.fetchOrExplain config
```

* `./awesomeapp explain` lists every key, where its value comes from, and the values that are
  present but nobody uses
* `./awesomeapp explain server.port` shows the details of a key and how to set it
* `./awesomeapp check` only checks that the configuration is valid

Anything else runs the program as usual. If your program already has commands with those names use
the functions from `Conferer.Explain`.

The values that come from sources are never shown, since they may be secrets. The defaults are, unless
the key uses `secretField`.

## Keys outside of the main type

Conferer can't know about the keys that are read later using functions like `fetchKey`. Declare them
so they are listed too:

```haskell
bodyKey :: ConfigKey Text
bodyKey = configKey "body" "Text of the response" "hello"

main = do
  config <- declare bodyKey <$> Conferer.mkConfig "awesomeapp"
  ...
  body <- fetchDeclared config bodyKey
```

If the keys depend on something that's only known while running use
`declareSubtree "tenants" "Limits of each tenant"`.

## Checking the descriptions

`lint` finds keys without a description (see `fieldDocs` on
[writing FromConfig instances](/docs/writing-fromconfig)) or that are used twice:

```haskell
lint (describeKeys "" (fetched @AppConfig)) `shouldBe` []
```
