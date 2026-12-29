module Conferer.Source.FilesSpec (spec) where

import Control.Exception
import Data.Text (Text, pack)
import System.Directory
import System.FilePath
import Test.Hspec

import Conferer.Config
import Conferer.Source.Files
import qualified Conferer.Source.Test as Test

spec :: Spec
spec = do
  describe "getFilePathFromEnv" $ do
    let
      path keys = do
        config <- emptyConfig & addSource (Test.fromConfig keys)
        getFilePathFromEnv configFileKey "properties" config
      withFile action = do
        dir <- getTemporaryDirectory
        let file = dir </> "conferer-files-spec.properties"
        bracket_ (writeFile file "") (removeFile file) $ action file

    it "uses the development file by default, even if it doesn't exist" $ do
      path [] `shouldReturn` "config" </> "development.properties"

    it "uses the environment for the default file" $ do
      path [("conferer.env", "production" :: Text)]
        `shouldReturn` "config" </> "production.properties"

    it "supports the deprecated name" $ do
      path [("env", "production")] `shouldReturn` "config" </> "production.properties"

    it "prefers the new name over the deprecated one" $ do
      path [("env", "a"), ("conferer.env", "b")] `shouldReturn` "config" </> "b.properties"

    it "uses the requested file" $ withFile $ \file -> do
      path [("conferer.config.file", pack file)] `shouldReturn` file

    it "fails if the requested file doesn't exist" $ do
      absolutePath <- makeAbsolute "nope.properties"
      path [("conferer.config.file", "nope.properties")]
        `shouldThrow` (== RequestedFileNotFound absolutePath ["conferer.config.file"])
