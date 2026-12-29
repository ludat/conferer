{-# LANGUAGE TypeApplications #-}
module Conferer.FromConfig.HspecSpec where

import Test.Hspec
import qualified Test.Hspec.Core.Runner as Hspec

import Conferer
import Conferer.Explain (lint)
import Conferer.FromConfig
import Conferer.Test
import Conferer.FromConfig.Hspec ()

spec :: Spec
spec = do
  describe "with an empty config" $ do
    it "throws an exception" $ do
      config <- configWith [] []
      unsafeFetchKey @Hspec.Config config "warp"
        `shouldThrow` anyException
  describe "a config that has a default" $ do
    it "doesn't throw" $ do
      config <- configWith [] []
      _ <- fetchKey @Hspec.Config config "hspec" configDef
      return ()
    it "keeps the filter predicate" $ do
      config <- configWith [] []
      fetchedValue <- fetchKey @Hspec.Config config "hspec" $
        configDef { Hspec.configFilterPredicate = Just $ const True }
      fmap ($ (["a"], "b")) (Hspec.configFilterPredicate fetchedValue) `shouldBe` Just True
  describe "explaining the keys" $ do
    it "lists the ones that the user can configure, with a description" $ do
      let schemas = describeKeys "" (fetched @Hspec.Config)
          foundKeys = schemaKey <$> (schemas >>= schemaChildren)
      foundKeys `shouldContain` ["dryRun"]
      foundKeys `shouldNotContain` ["filterPredicate"]
      lint schemas `shouldBe` []
