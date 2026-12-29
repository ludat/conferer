-- |
-- Copyright: (c) 2019 Lucas David Traverso
-- License: MPL-2.0
-- Maintainer: Lucas David Traverso <lucas6246@gmail.com>
-- Stability: stable
-- Portability: portable
--
-- FromConfig instance for hedis
{-# OPTIONS_GHC -fno-warn-orphans #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE CPP #-}
module Conferer.FromConfig.Hedis where

import Conferer.FromConfig
#if MIN_VERSION_hedis(0,10,0)
import Conferer.Config
#endif

import qualified Database.Redis as Redis
import qualified Data.Text as Text
import qualified Text.Read as Text
import Data.Dynamic
#if MIN_VERSION_hedis(0,16,0)
import qualified Network.Socket as NS
#endif

#if MIN_VERSION_hedis(0,16,0)
-- | Since hedis 0.16 the host and port are merged into a single
-- 'Redis.ConnectAddr'. To keep the same configuration keys as before
-- (@host@ and @port@) we read the port into this type, which mirrors
-- the old @PortID@ from hedis: either a port number or the path to a
-- unix socket.
data PortOrUnixSocket
  = PortNumber NS.PortNumber
  | UnixSocket String
  deriving (Eq, Show)

instance FromConfig PortOrUnixSocket where
  fromConfig = fetchFromConfigWith (\t -> do
      case Text.readMaybe $ Text.unpack t of
        Just n -> return $ PortNumber n
        Nothing -> do
#ifdef mingw32_HOST_OS
          Nothing
#else
          return $ UnixSocket $ Text.unpack t
#endif
    )

-- | Split a 'Redis.ConnectAddr' into the values used for the @host@ and
-- @port@ keys. For unix sockets the host is kept as the one from
-- 'Redis.defaultConnectInfo' since it is ignored anyway.
deconstructConnectAddr :: Redis.ConnectAddr -> (NS.HostName, PortOrUnixSocket)
deconstructConnectAddr = \case
  Redis.ConnectAddrHostPort host port -> (host, PortNumber port)
  Redis.ConnectAddrUnixSocket path ->
    case Redis.connectAddr Redis.defaultConnectInfo of
      Redis.ConnectAddrHostPort host _ -> (host, UnixSocket path)
      Redis.ConnectAddrUnixSocket _ -> ("localhost", UnixSocket path)

-- | Build a 'Redis.ConnectAddr' from the @host@ and @port@ values
constructConnectAddr :: NS.HostName -> PortOrUnixSocket -> Redis.ConnectAddr
constructConnectAddr host = \case
  PortNumber port -> Redis.ConnectAddrHostPort host port
  UnixSocket path -> Redis.ConnectAddrUnixSocket path
#else
instance FromConfig Redis.PortID where
  fromConfig = fetchFromConfigWith (\t -> do
      case Text.readMaybe $ Text.unpack t of
        Just n -> return $ Redis.PortNumber n
        Nothing -> do
#ifdef mingw32_HOST_OS
          Nothing
#else
          return $ Redis.UnixSocket $ Text.unpack t
#endif
    )
#endif

-- | Deconstruct a 'Redis.ConnectInfo' into a many key/dynamic pairs to
-- provide valid defaults for downstream 'fetchFromConfig'
deconstructConnInfoToDefaults :: Redis.ConnectInfo -> [(Key, Dynamic)]
deconstructConnInfoToDefaults Redis.ConnInfo{..} =
#if MIN_VERSION_hedis(0,16,0)
  let (connectHost, connectPort) = deconstructConnectAddr connectAddr
  in
#endif
  [ ("host", toDyn connectHost)
  , ("port", toDyn connectPort)
  , ("auth", toDyn connectAuth)
  , ("database", toDyn connectDatabase)

  , ("maxConnections", toDyn connectMaxConnections)
  , ("maxIdleTime", toDyn connectMaxIdleTime)
  , ("timeout", toDyn connectTimeout)
#if MIN_VERSION_hedis(0,10,2)
  , ("tlsParams", toDyn connectTLSParams)
#endif
#if MIN_VERSION_hedis(0,16,0)
  , ("username", toDyn connectUsername)
  , ("numStripes", toDyn connectNumStripes)
  , ("hooks", toDyn connectHooks)
  , ("poolLabel", toDyn connectPoolLabel)
#endif
  ]

instance DefaultConfig Redis.ConnectInfo where
  configDef = Redis.defaultConnectInfo

instance FromConfig Redis.ConnectInfo where
  fromConfig = opaque $ \key originalConfig -> do
    firstConfig <- addDefaultsAfterDeconstructingToDefaults deconstructConnInfoToDefaults key originalConfig

-- For hedis < 0.10.0 `Redis.parseConnectInfo` doesn't exist so in that case
-- we simply avoid reading the url directly from key, and instead we directly
-- act as if it wasn't present
#if MIN_VERSION_hedis(0,10,0)
    config <-
      getKeyFromSources (key /. "url") firstConfig
        >>= \case
        FoundInSources connectionString i k -> do
          case Redis.parseConnectInfo $ Text.unpack connectionString of
            Right Redis.ConnInfo{..} -> do
#if MIN_VERSION_hedis(0,16,0)
              let (connectHost, connectPort) = deconstructConnectAddr connectAddr
#endif
              return $
                firstConfig
                & addDefaults
                    [ (key /. "host", toDyn connectHost)
                    , (key /. "port", toDyn connectPort)
                    , (key /. "auth", toDyn connectAuth)
                    , (key /. "database", toDyn connectDatabase)
#if MIN_VERSION_hedis(0,16,0)
                    , (key /. "username", toDyn connectUsername)
#endif
                    ]
            Left _e ->
              throwConfigParsingError @Redis.ConnectInfo k connectionString i originalConfig
        _ -> do
          return firstConfig
#else
    config <- return firstConfig
#endif
#if MIN_VERSION_hedis(0,16,0)
    connectAddr <- constructConnectAddr
      <$> fetchFromConfig (key /. "host") config
      <*> fetchFromConfig (key /. "port") config
#else
    connectHost <- fetchFromConfig (key /. "host") config
    connectPort <- fetchFromConfig (key /. "port") config
#endif
    connectAuth <- fetchFromConfig (key /. "auth") config
    connectDatabase <- fetchFromConfig (key /. "database") config

    connectMaxConnections <- fetchFromConfig (key /. "maxConnections") config
    NotUserConfigurable connectMaxIdleTime <- fetchFromConfig (key /. "maxIdleTime") config
    connectTimeout <- fmap unwrapNotConfigurable <$> fetchFromConfig (key /. "timeout") config
#if MIN_VERSION_hedis(0,10,2)
    connectTLSParams <- fmap unwrapNotConfigurable <$> fetchFromConfig (key /. "tlsParams") config
#endif
#if MIN_VERSION_hedis(0,16,0)
    connectUsername <- fetchFromConfig (key /. "username") config
    connectNumStripes <- fetchFromConfig (key /. "numStripes") config
    NotUserConfigurable connectHooks <- fetchFromConfig (key /. "hooks") config
    connectPoolLabel <- fetchFromConfig (key /. "poolLabel") config
#endif
    pure Redis.ConnInfo{..}
