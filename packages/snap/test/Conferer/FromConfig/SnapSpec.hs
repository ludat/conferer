{-# LANGUAGE TypeApplications #-}
module Conferer.FromConfig.SnapSpec where

import Test.Hspec

import Conferer hiding (Config)
import Conferer.Explain (lint)
import Conferer.FromConfig
import Conferer.Test
import Conferer.FromConfig.Snap ()
import Snap.Http.Server.Config
import Snap.Internal.Core
import Data.Maybe (isJust)

spec :: Spec
spec = do
  describe "fetching a snap configuration without a default" $ do
    it "returns snap empty config" $ do
      -- Snap config is based around lots of maybes so it possible to create
      -- one even if there is no default value
      config <- configWith [] []
      fetchedValue <- unsafeFetchKey @(Config Snap ()) config "snap"
      getPort fetchedValue
        `shouldBe` getPort (configDef :: Config Snap ())
  describe "fetching a snap configuration that has the default" $ do
    it "returns snap default config" $ do
      config <- configWith [] []
      fetchedValue <- fetchKey @(Config Snap ()) config "snap" configDef
      getPort fetchedValue
        `shouldBe` getPort (configDef :: Config Snap ())
  describe "fetching a snap configuration overriding its port" $ do
    it "returns a snap config with its port set to the overriden one" $ do
      config <- configWith [] [("snap.port", "5555")]
      fetchedValue <- fetchKey @(Config Snap ()) config "snap" configDef
      getPort fetchedValue
        `shouldBe` Just 5555
  describe "fetching a snap configuration overriding its port" $ do
    it "returns a snap config with its port set to the overriden one" $ do
      config <- configWith [] []
      fetchedValue <- fetchKey @(Config Snap ()) config "snap"
        $ setPort 5555 (configDef :: Config Snap ())
      getPort fetchedValue
        `shouldBe` Just 5555
  describe "fetching a snap configuration overriding its port" $ do
    it "returns a snap config with its port set to the overriden one" $ do
      config <- configWith [] [("snap.other", "55")]
      fetchedValue <- fetchKey @(Config Snap Int) config "snap" configDef
      getOther fetchedValue
        `shouldBe` Just 55

  describe "fetching a snap configuration with an error handler" $ do
    it "keeps it" $ do
      config <- configWith [] []
      fetchedValue <- fetchKey @(Config Snap ()) config "snap"
        $ setErrorHandler (const $ return ()) (configDef :: Config Snap ())
      isJust (getErrorHandler fetchedValue) `shouldBe` True
    it "keeps the startup hook" $ do
      config <- configWith [] []
      fetchedValue <- fetchKey @(Config Snap ()) config "snap"
        $ setStartupHook (const $ return ()) (configDef :: Config Snap ())
      isJust (getStartupHook fetchedValue) `shouldBe` True
  describe "explaining the keys" $ do
    it "lists the ones that the user can configure, with a description" $ do
      let schemas = describeKeys "" (fetched @(Config Snap ()))
          foundKeys = schemaKey <$> (schemas >>= schemaChildren)
      foundKeys `shouldContain` ["hostname", "locale", "port"]
      foundKeys `shouldNotContain` ["errorHandler"]
      lint schemas `shouldBe` []
