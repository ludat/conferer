{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE CPP #-}
module Conferer.FromConfig.WarpSpec where

import Test.Hspec
import Network.Wai.Handler.Warp
#if MIN_VERSION_warp(3,4,13)
import Network.Wai.Handler.Warp.Internal (Settings(..))
import Data.Maybe (isJust, isNothing)
#endif

import Conferer
import Conferer.Explain (lint)
import Conferer.FromConfig
import Conferer.Test
import Conferer.FromConfig.Warp ()

portAndHostShouldBe :: Settings -> (Port, HostPreference) -> Expectation
portAndHostShouldBe fetchedSettings (port, host) = do
  getPort fetchedSettings `shouldBe` port
  getHost fetchedSettings `shouldBe` host

spec :: Spec
spec = do
  let defaultPort = getPort configDef
      defaultHost = getHost configDef

  describe "fetching a warp configuration from a totally empty config" $ do
    it "throws an exception" $ do
      config <- configWith [] []
      unsafeFetchKey @Settings config "warp"
        `shouldThrow` anyException
  describe "fetching a warp configuration that has the default" $ do
    it "returns warp default config" $ do
      config <- configWith [] []
      fetchedValue <- fetchKey config "warp" configDef
      fetchedValue `portAndHostShouldBe` (defaultPort, defaultHost)
  describe "fetching a warp configuration overridnig its port" $ do
    it "returns a warp config with its port set to the overriden one" $ do
      config <- configWith [] [("warp.port", "9999")]
      fetchedValue <- fetchKey config "warp" configDef
      fetchedValue `portAndHostShouldBe` (9999, defaultHost)
  describe "fetching a warp configuration overriding its host" $ do
    it "returns a warp config with its host set to the overriden one" $ do
      config <- configWith [] [("warp.host", "!6")]
      fetchedValue <- fetchKey config "warp" configDef
      fetchedValue `portAndHostShouldBe` (defaultPort, "!6")
#if MIN_VERSION_warp(3,4,13)
  describe "fetching a warp configuration with fields that are not user configurable" $ do
    it "keeps the defaults for serverState and onConnectionException" $ do
      config <- configWith [] []
      fetchedValue <- fetchKey config "warp" configDef
      isNothing (settingsServerState fetchedValue) `shouldBe` True
#if MIN_VERSION_warp(3,4,16)
      isNothing (settingsOnConnectionException fetchedValue) `shouldBe` True
#endif
#endif
#if MIN_VERSION_warp(3,4,16)
    it "keeps a custom onConnectionException from the default settings" $ do
      config <- configWith [] [("warp.port", "9999")]
      let customDefault = configDef { settingsOnConnectionException = Just (\_ _ -> pure ()) }
      fetchedValue <- fetchKey config "warp" customDefault
      isJust (settingsOnConnectionException fetchedValue) `shouldBe` True
      getPort fetchedValue `shouldBe` 9999
#endif
#if MIN_VERSION_warp(3,4,21)
  describe "fetching a warp configuration with unsafeClose" $ do
    it "keeps the default for unsafeClose" $ do
      config <- configWith [] []
      fetchedValue <- fetchKey config "warp" configDef
      settingsUnsafeClose fetchedValue `shouldBe` settingsUnsafeClose configDef
    it "returns a warp config with unsafeClose set to the overriden one" $ do
      config <- configWith [] [("warp.unsafeClose", "true")]
      fetchedValue <- fetchKey config "warp" configDef
      settingsUnsafeClose fetchedValue `shouldBe` True
#endif
  describe "explaining the keys" $ do
    it "lists the ones that the user can configure, with a description" $ do
      let schemas = describeKeys "" (fetched @Settings)
          keys = schemaKey <$> (schemas >>= schemaChildren)
      keys `shouldContain` ["port", "host", "timeout"]
      keys `shouldNotContain` ["onOpen"]
      lint schemas `shouldBe` []
