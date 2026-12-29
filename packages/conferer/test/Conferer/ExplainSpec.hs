{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}
module Conferer.ExplainSpec (spec) where

import Data.Function ((&))
import Data.List (isInfixOf)
import Data.Text (Text)
import GHC.Generics
import Test.Hspec

import Conferer (mkConfig')
import Conferer.Config (Config)
import Conferer.ConfigKey
import Conferer.Explain
import Conferer.FromConfig
import qualified Conferer.Source.CLIArgs as Cli
import qualified Conferer.Source.Env as Env
import Conferer.Source.Files
import qualified Conferer.Source.PropertiesFile as PropertiesFile

data Db = Db
  { dbHost :: Text
  , dbPort :: Int
  } deriving (Generic, Show, Eq)

instance FromConfig Db where
  fieldDocs = [ doc @"dbHost" "Host of the database", doc @"dbPort" "Its port" ]

data App = App
  { appServerPort :: Int
  , appSecret :: Text
  , appDb :: Maybe Db
  , appWorkers :: [Db]
  , appNext :: Maybe App
  } deriving (Generic, Show, Eq)

instance FromConfig App where
  fieldDocs = [ doc @"appServerPort" "Port to listen on" ]

appDefault :: App
appDefault = App 80 "hidden" Nothing [] Nothing

config :: [String] -> [(String, String)] -> IO Config
config args env =
  mkConfig' []
    [ pure $ return $ Cli.fromArgs args
    , pure $ return $ Env.fromEnvList env "app"
    , properties <$> fileFromEnv configFileKey "properties"
    ]
  where
    properties getPath = do
      path <- getPath
      return $ PropertiesFile.fromFileContent path "conferer.env=late\n"

body :: ConfigKey Text
body = configKey "body" "Text of the response" "hi"

unused :: Config -> IO [(Key, UnusedReason)]
unused c = fmap (\k -> (unusedKey k, unusedReason k)) <$> unusedKeys c appDefault

shouldHaveLine :: String -> [String] -> Expectation
shouldHaveLine text parts =
  lines text `shouldSatisfy` any (\line -> all (`isInfixOf` line) parts)

spec :: Spec
spec = do
  describe "explain" $ do
    it "lists the keys with the origin of their values" $ do
      text <- config ["--secret=a"] [("APP_SERVERPORT", "7")] >>= (`explain` appDefault)
      text `shouldHaveLine` ["serverport", "Int", "env var 'APP_SERVERPORT'"]
      text `shouldHaveLine` ["secret", "Text", "cli param '--secret'"]
      text `shouldHaveLine` ["Port to listen on"]
      text `shouldHaveLine` ["db", "Db", "not set"]

    it "never shows the values from the sources" $ do
      text <- config ["--secret=passw0rd"] [] >>= (`explain` appDefault)
      text `shouldNotContain` "passw0rd"

    it "shows what's missing instead of failing" $ do
      text <- config [] [("APP_DB_HOST", "prod")] >>= (`explain` appDefault)
      text `shouldHaveLine` ["db", "INCOMPLETE, missing: db.port"]

    it "includes the keys that configure the sources" $ do
      text <- config [] [("APP_CONFERER_ENV", "production")] >>= (`explain` appDefault)
      text `shouldHaveLine` ["conferer.env", "String", "env var 'APP_CONFERER_ENV'"]
      text `shouldHaveLine` ["conferer.config.file", "calculated from 'conferer.env'"]

    it "includes declared keys" $ do
      text <- declare body <$> config [] [] >>= (`explain` appDefault)
      text `shouldHaveLine` ["body", "Text", "default"]

  describe "explainKey" $ do
    let explained key env = do
          c <- config [] env
          explainKey c appDefault key

    it "explains how to set it" $ do
      Right text <- explained "db.port" []
      text `shouldHaveLine` ["db.port :: Int"]
      text `shouldHaveLine` ["1.", "--db.port="]
      text `shouldHaveLine` ["2.", "APP_DB_PORT"]

    it "works inside of lists and recursive types" $ do
      Right text <- explained "next.next.workers.a.port" []
      text `shouldHaveLine` ["next.next.workers.a.port :: Int"]

    it "only shows the sources that can set the keys used by sources" $ do
      Right text <- explained "conferer.env" []
      text `shouldHaveLine` ["2.", "APP_CONFERER_ENV"]
      text `shouldNotContain` "3."

    it "suggests the right key" $ do
      Left text <- explained "server.port" []
      text `shouldContain` "Did you mean 'serverport'?"

  describe "unusedKeys" $ do
    let tooLate = ("conferer.env", TooLate)

    it "finds keys that nobody declared" $ do
      c <- config [] [("APP_SERVER_PORT", "1"), ("APP_FOO", "1"), ("APP_SECRET", "1")]
      unused c `shouldReturn`
        [ ("foo", NotDeclared Nothing)
        , ("server.port", NotDeclared $ Just "serverport")
        , tooLate
        ]

    it "finds a value in a key that only contains others" $ do
      c <- config [] [("APP_DB", "1")]
      unused c `shouldReturn` [("db", NotDeclared Nothing), tooLate]

    it "ignores declared keys" $ do
      c <- config [] [("APP_BODY", "1"), ("APP_TENANTS_A_LIMIT", "1")]
      unused (c & declare body & declareSubtree "tenants" "Limits") `shouldReturn` [tooLate]

    it "knows about lists" $ do
      c <- config []
        [ ("APP_WORKERS_KEYS", "a"), ("APP_WORKERS_A_HOST", "h")
        , ("APP_WORKERS_PROTOTYPE_PORT", "1"), ("APP_WORKERS_A_FOO", "h") ]
      unused c `shouldReturn` [("workers.a.foo", NotDeclared Nothing), tooLate]

  describe "check" $ do
    it "has no errors with a valid configuration" $ do
      (errors, _) <- config [] [] >>= (`check` appDefault)
      errors `shouldBe` []

    it "returns every error" $ do
      (errors, _) <- config [] [("APP_SERVERPORT", "x"), ("APP_DB_HOST", "h")] >>= (`check` appDefault)
      length errors `shouldBe` 2

  describe "deprecated names" $ do
    it "still work" $ do
      text <- config [] [("APP_ENV", "production")] >>= (`explain` appDefault)
      text `shouldHaveLine` ["conferer.env", "env var 'APP_ENV'"]
      text `shouldNotContain` "'APP_ENV': the program"

  describe "fetchDeclared" $ do
    it "gets the value or the default" $ do
      c <- declare body <$> config [] [("APP_BODY", "yo")]
      fetchDeclared c body `shouldReturn` "yo"
      d <- declare body <$> config [] []
      fetchDeclared d body `shouldReturn` "hi"

    it "fails if it wasn't declared" $ do
      c <- config [] []
      fetchDeclared c body `shouldThrow` (== UndeclaredKey "body")

  describe "lint" $ do
    it "finds undocumented keys" $ do
      lint (describeKeys "" $ fetched @Db) `shouldBe` []
      lint (describeKeys "" $ fetched @App) `shouldContain` [Undocumented "secret"]

    it "finds duplicated keys" $ do
      let twice = (,) <$> field @Int "a" "One" <*> field @Int "a" "Other"
      lint (describeKeys "" twice) `shouldBe` [Duplicated "a"]
