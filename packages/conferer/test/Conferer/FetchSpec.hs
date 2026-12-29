{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE ApplicativeDo #-}
module Conferer.FetchSpec (spec) where

import Data.Foldable (toList)
import Data.Maybe (listToMaybe)
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Typeable (Typeable)
import Test.Hspec

import Conferer.FromConfig.Extended

data Db = Db
  { dbHost :: Text
  , dbPort :: Int
  } deriving (Generic, Show, Eq)

instance FromConfig Db where
  fieldDocs = [ doc @"dbHost" "Where the database is" ]

data App = App
  { appDb :: Maybe Db
  , appServers :: [Db]
  , appSeed :: Int
  } deriving (Generic, Show, Eq)

instance FromConfig App where
  fieldDocs = [ doc @"appDb" "The database" ]

data Tree = Tree
  { treeName :: Text
  , treeNext :: Maybe Tree
  , treeChildren :: Maybe [Tree]
  } deriving (Generic, Show, Eq)

instance FromConfig Tree

newtype Port = Port Int
  deriving (Show, Eq, FromConfig)

data Login = Login
  { user :: Text
  , host :: Text
  } deriving (Show, Eq)

instance FromConfig Login where
  fromConfig =
    derivingFrom "url" "Everything in a single value" parseUrl
      (\(u, h) -> [("user", toDyn u), ("host", toDyn h)]) $ do
        user <- field "user" "Name of the user"
        host <- field "host" "Host to connect to"
        pure Login {..}
    where
      parseUrl text = case Text.splitOn "@" text of
        [u, h] -> Just (u, h)
        _ -> Nothing

data Storage = S3 Text | Disk Text
  deriving (Show, Eq)

instance FromConfig Storage where
  fromConfig = oneOf "type"
    [ ("s3", S3 <$> field "bucket" "Name of the bucket")
    , ("disk", Disk <$> field "path" "Directory")
    ]

run :: forall a. (FromConfig a, Typeable a) => [(Key, Text)] -> IO (Result a)
run keys = configWith keys >>= fetchResult ""

origins :: Result a -> [(Key, Origin)]
origins result = [ (entryKey entry, entryOrigin entry) | entry <- resultEntries result ]

problems :: Result a -> [Problem]
problems = either toList (const []) . resultValue

keysOf :: [Schema] -> [Key]
keysOf = fmap schemaKey

spec :: Spec
spec = do
  describe "describeKeys" $ do
    it "lists the top level keys" $ do
      keysOf (describeKeys "" (fetched @App) >>= schemaChildren)
        `shouldBe` ["db", "servers", "seed"]

    it "has the type, description and kind of the keys" $ do
      let schemas = describeKeys "" (fetched @App) >>= schemaChildren
      fmap schemaDescription schemas `shouldBe` [Just "The database", Nothing, Nothing]
      fmap (show . schemaType) schemas `shouldBe` ["Db", "[Db]", "Int"]
      fmap schemaKind schemas `shouldBe` [Group, List, SingleValue]
      fmap schemaOptional schemas `shouldBe` [True, False, False]

    it "describes the items of a list using the prototype" $ do
      let servers = (describeKeys "" (fetched @App) >>= schemaChildren) !! 1
      keysOf (schemaChildren servers >>= schemaChildren)
        `shouldBe` ["servers.prototype.host", "servers.prototype.port"]

    it "allows exploring recursive types" $ do
      let next schemas = listToMaybe [ s | s <- schemas >>= schemaChildren, not (null $ schemaChildren s) ]
          level2 = next (describeKeys "" $ fetched @Tree) >>= \level1 -> next [level1]
      fmap schemaKey level2 `shouldBe` Just "next.next"

    it "lists every option of a oneOf" $ do
      let schemas = describeKeys "" (fetched @Storage) >>= schemaChildren
      keysOf schemas `shouldBe` ["type", "bucket", "path"]
      fmap schemaKind (take 1 schemas) `shouldBe` [Choice ["s3", "disk"]]
      fmap schemaOnlyIf schemas
        `shouldBe` [Nothing, Just ("type", "s3"), Just ("type", "disk")]

  describe "runFetch" $ do
    it "reports every problem at once" $ do
      result <- run @Db []
      length (problems result) `shouldBe` 2

    it "says where the values came from" $ do
      config <- configWith [("port", "7")]
      result <- fetchResult @Db "" $ config & addDefault "" (Db "localhost" 1)
      origins result `shouldBe`
        [ ("host", FromDefault (Just "\"localhost\""))
        , ("port", FromSource 0 "port")
        ]

    it "only reads keys that were described" $ do
      let described = keysOf . concatMap schemaChildren . describeKeys ""
      login <- run @Login [("url", "ana@prod")]
      fmap fst (origins login) `shouldMatchList` described (fetched @Login)
      storage <- run @Storage [("type", "s3"), ("bucket", "b")]
      fmap fst (origins storage) `shouldMatchList` described (fetched @Storage)

    it "supports deriving instances for newtypes" $ do
      result <- run @Port [("", "80")]
      resultValue result `shouldBe` Right (Port 80)

  describe "optional values" $ do
    it "are Nothing if nothing was set" $ do
      result <- run @(Maybe Db) []
      resultValue result `shouldBe` Right Nothing

    it "fail if only some keys were set" $ do
      result <- run @(Maybe Db) [("host", "prod")]
      problems result `shouldBe`
        [MissingProblem $ missingRequiredKey @Int "port" emptyConfig]

    it "are Nothing if there are only defaults for some keys" $ do
      config <- configWith []
      result <- fetchResult @(Maybe Db) "" $ config & addDefault @Text "host" "localhost"
      resultValue result `shouldBe` Right Nothing

    it "may be recursive" $ do
      result <- run [("name", "a"), ("next.name", "b"), ("children.0.name", "c")]
      let leaf name = Tree name Nothing Nothing
      resultValue result `shouldBe` Right (Tree "a" (Just $ leaf "b") (Just [leaf "c"]))

  describe "derivingFrom" $ do
    it "uses the value as defaults for the other keys" $ do
      result <- run [("url", "ana@prod"), ("host", "replica")]
      resultValue result `shouldBe` Right (Login "ana" "replica")
      origins result `shouldBe`
        [ ("url", FromSource 0 "url")
        , ("user", DerivedFrom "url")
        , ("host", FromSource 0 "host")
        ]

    it "is optional" $ do
      result <- run [("user", "ana"), ("host", "prod")]
      resultValue result `shouldBe` Right (Login "ana" "prod")

    it "fails if the value is invalid even if the other keys are present" $ do
      result <- run @Login [("url", "bad"), ("user", "ana"), ("host", "prod")]
      length (problems result) `shouldBe` 1

  describe "oneOf" $ do
    it "doesn't require the keys of the other options" $ do
      result <- run [("type", "S3"), ("bucket", "b")]
      resultValue result `shouldBe` Right (S3 "b")
      origins result `shouldBe`
        [ ("type", FromSource 0 "type")
        , ("path", NotApplicable)
        , ("bucket", FromSource 0 "bucket")
        ]

    it "doesn't run the other options" $ do
      wasRun <- newIORef False
      config <- configWith [("type", "a")]
      result <- runFetch "" config $ oneOf "type"
        [ ("a", pure ())
        , ("b", opaque $ \_ _ -> writeIORef wasRun True)
        ]
      resultValue result `shouldBe` Right ()
      readIORef wasRun `shouldReturn` False

    it "fails with an unknown option" $ do
      result <- run @Storage [("type", "ftp")]
      problems result `shouldBe`
        [InvalidProblem $ configParsingError @Text "type" "ftp" 0 emptyConfig]

  describe "secretField" $ do
    it "doesn't have the default on the origin" $ do
      config <- configWith []
      result <- runFetch "" (config & addDefault @Text "password" "1234") $
        secretField @(Maybe Text) "password" "Password"
      resultValue result `shouldBe` Right (Just "1234")
      origins result `shouldBe` [("password", FromDefault Nothing)]
