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
{-# LANGUAGE ApplicativeDo #-}
module Conferer.FromConfig.Hedis where

import Conferer.FromConfig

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

#if MIN_VERSION_hedis(0,10,0)
-- | Get the defaults for the keys that can be part of a url
deconstructUrlToDefaults :: Redis.ConnectInfo -> [(Key, Dynamic)]
deconstructUrlToDefaults connectInfo =
  filter ((`elem` ["host", "port", "auth", "database", "username"]) . fst) $
    deconstructConnInfoToDefaults connectInfo
#endif

instance FromConfig Redis.ConnectInfo where
  fromConfig =
    withDefaults deconstructConnInfoToDefaults $
-- For hedis < 0.10.0 `Redis.parseConnectInfo` doesn't exist so the url is not
-- supported
#if MIN_VERSION_hedis(0,10,0)
    derivingFrom "url" "Url of the server, the other keys have priority over it"
      (either (const Nothing) Just . Redis.parseConnectInfo . Text.unpack)
      deconstructUrlToDefaults $
#endif
    do
#if MIN_VERSION_hedis(0,16,0)
      connectAddr <- constructConnectAddr
        <$> field "host" "Host of the server"
        <*> field "port" "Port of the server, or path of a unix socket"
#else
      connectHost <- field "host" "Host of the server"
      connectPort <- field "port" "Port of the server, or path of a unix socket"
#endif
      connectAuth <- secretField "auth" "Password of the server"
      connectDatabase <- field "database" "Index of the database to use"
      connectMaxConnections <- field "maxConnections" "Maximum number of connections to keep open"
      connectMaxIdleTime <- internalField "maxIdleTime"
      connectTimeout <- internalField "timeout"
#if MIN_VERSION_hedis(0,10,2)
      connectTLSParams <- internalField "tlsParams"
#endif
#if MIN_VERSION_hedis(0,16,0)
      connectUsername <- field "username" "Name of the user"
      connectNumStripes <- field "numStripes" "Number of stripes of the connection pool"
      connectHooks <- internalField "hooks"
      connectPoolLabel <- field "poolLabel" "Label of the connection pool"
#endif
      pure Redis.ConnInfo{..}
