{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE CPP #-}
module Conferer.FromConfig.HedisSpec where

import Test.Hspec
import Conferer.FromConfig.Hedis ()
import Database.Redis
import Data.Maybe (isJust)
import qualified Network.TLS as TLS

import Conferer
import Conferer.Config (addDefault)
import Conferer.FromConfig
import Conferer.Test
#if MIN_VERSION_hedis(0,16,0)
import Conferer.FromConfig.Hedis (PortOrUnixSocket(..))
#endif

#if MIN_VERSION_hedis(0,16,0)
type PortID = PortOrUnixSocket

portAndHostShouldBe :: ConnectInfo -> (PortID, String) -> Expectation
portAndHostShouldBe fetchedSettings (port, host) =
  connectAddr fetchedSettings `shouldBe` case port of
    PortNumber n -> ConnectAddrHostPort host n
    UnixSocket path -> ConnectAddrUnixSocket path

spec :: Spec
spec = do
  let defaultPort = PortNumber 6379
      defaultHost = "localhost"
#else
portAndHostShouldBe :: ConnectInfo -> (PortID, String) -> Expectation
portAndHostShouldBe fetchedSettings (port, host) = do
  connectPort fetchedSettings `shouldBe` port
  connectHost fetchedSettings `shouldBe` host

spec :: Spec
spec = do
  let defaultPort = connectPort configDef
      defaultHost = connectHost configDef
#endif
  describe "fetching a hedis configuration from a totally empty config" $ do
    it "throws an exception" $ do
      config <- configWith [] []
      unsafeFetchKey @ConnectInfo config "hedis"
        `shouldThrow` anyException

  describe "with no configuration" $ do
    it "returns hedis default config" $ do
      config <- configWith [] []
      fetchedValue <- fetchKey config "hedis" configDef
      fetchedValue `portAndHostShouldBe` (defaultPort, defaultHost)

  describe "with configured port" $ do
    it "return a hedis config with that port" $ do
      config <- configWith [] [("hedis.port", "9999")]
      fetchedValue <- fetchKey config "hedis" configDef
      fetchedValue `portAndHostShouldBe` (PortNumber 9999, defaultHost)

  describe "with configured maxConnections" $ do
    it "returns a hedis config with that max connections" $ do
      config <- configWith [] [("hedis.maxConnections", "6")]
      fetchedValue <- fetchKey config "hedis" configDef
      connectMaxConnections fetchedValue
        `shouldBe` 6


#if MIN_VERSION_hedis(0,10,0)
  describe "with a url configured" $ do
    it "returns a hedis config with host, port, auth and database from the url" $ do
      config <- configWith [] [("hedis.url", "redis://username:password@host:42")]
      fetchedValue <- fetchKey config "hedis" configDef
      fetchedValue `portAndHostShouldBe` (PortNumber 42, "host")

    describe "and something url defined configured by itself" $ do
      it "returns a hedis config with the more specific configured value" $ do
        config <- configWith
          []
          [ ("hedis.url", "redis://username:password@host:42")
          , ("hedis.port", "72")
          ]
        fetchedValue <- fetchKey config "hedis" configDef
        fetchedValue `portAndHostShouldBe` (PortNumber 72, "host")

    describe "and a something not defined in url" $ do
      it "returns a hedis config with that value as well" $ do
        config <- configWith
          []
          [ ("hedis.url", "redis://username:password@host:42")
          , ("hedis.maxConnections", "70")
          ]
        fetchedValue <- fetchKey config "hedis" configDef
        fetchedValue `portAndHostShouldBe` (PortNumber 42, "host")
        connectMaxConnections fetchedValue
          `shouldBe` 70

    describe "and a default not present in url" $ do
      it "returns a hedis config with the right default" $ do
        config <- configWith
          []
          [ ("hedis.url", "redis://username:password@host:42")
          ]
        fetchedValue <- fetchKey config "hedis" $ configDef {connectMaxConnections = 73}
        fetchedValue `portAndHostShouldBe` (PortNumber 42, "host")
        connectMaxConnections fetchedValue
          `shouldBe` 73
#endif

#if MIN_VERSION_hedis(0,16,0)
  describe "with a unix socket configured as port" $ do
#ifdef mingw32_HOST_OS
    it "fails since unix sockets are not supported on windows" $ do
      config <- configWith [] [("hedis.port", "/tmp/redis.sock")]
      fetchKey config "hedis" (configDef :: ConnectInfo)
        `shouldThrow` anyException
#else
    it "returns a hedis config connecting to that unix socket" $ do
      config <- configWith [] [("hedis.port", "/tmp/redis.sock")]
      fetchedValue <- fetchKey config "hedis" configDef
      connectAddr fetchedValue
        `shouldBe` ConnectAddrUnixSocket "/tmp/redis.sock"
#endif

  describe "with a default connecting to a unix socket" $ do
    it "keeps the unix socket" $ do
      config <- configWith [] []
      fetchedValue <- fetchKey config "hedis" $
        configDef {connectAddr = ConnectAddrUnixSocket "/tmp/redis.sock"}
      connectAddr fetchedValue
        `shouldBe` ConnectAddrUnixSocket "/tmp/redis.sock"

  describe "with configured username, numStripes and poolLabel" $ do
    it "returns a hedis config with those values" $ do
      config <- configWith []
        [ ("hedis.username", "user")
        , ("hedis.numStripes", "4")
        , ("hedis.poolLabel", "label")
        ]
      fetchedValue <- fetchKey config "hedis" configDef
      connectUsername fetchedValue `shouldBe` Just "user"
      connectNumStripes fetchedValue `shouldBe` Just 4
      connectPoolLabel fetchedValue `shouldBe` "label"

  describe "with a url with a username" $ do
    it "returns a hedis config with the username from the url" $ do
      config <- configWith [] [("hedis.url", "redis://username:password@host:42")]
      fetchedValue <- fetchKey config "hedis" configDef
      connectUsername fetchedValue `shouldBe` Just "username"
      connectAuth fetchedValue `shouldBe` Just "password"
#endif

  describe "with a default that has values the user can't configure" $ do
    it "keeps them" $ do
      config <- configWith [] []
      fetchedValue <- fetchKey config "hedis" configDef { connectTimeout = Just 5 }
      connectTimeout fetchedValue `shouldBe` Just 5
#if MIN_VERSION_hedis(0,10,2)
    it "keeps the tls params" $ do
      config <- configWith [] []
      fetchedValue <- fetchKey config "hedis" $
        configDef { connectTLSParams = Just $ TLS.defaultParamsClient "host" "" }
      isJust (connectTLSParams fetchedValue) `shouldBe` True
#endif

  describe "explaining the keys" $ do
    it "lists the ones that the user can configure" $ do
      let foundKeys = fmap schemaKey $ describeKeys "" (fetched @ConnectInfo) >>= schemaChildren
      foundKeys `shouldContain` ["host", "port", "auth", "database", "maxConnections"]
      foundKeys `shouldNotContain` ["timeout"]
#if MIN_VERSION_hedis(0,10,0)
    it "knows which values came from the url" $ do
      config <- configWith [] [("url", "redis://username:password@host:42"), ("port", "72")]
      result <- fetchResult @ConnectInfo "" $ addDefault "" (configDef @ConnectInfo) config
      let origin key = [ entryOrigin entry | entry <- resultEntries result, entryKey entry == key ]
      origin "host" `shouldBe` [DerivedFrom "url"]
      origin "auth" `shouldBe` [DerivedFrom "url"]
      origin "port" `shouldBe` [FromSource 0 "port"]
#endif
