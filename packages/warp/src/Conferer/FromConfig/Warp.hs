-- |
-- Copyright: (c) 2019 Lucas David Traverso
-- License: MPL-2.0
-- Maintainer: Lucas David Traverso <lucas6246@gmail.com>
-- Stability: stable
-- Portability: portable
--
-- FromConfig instance for warp
{-# OPTIONS_GHC -fno-warn-orphans #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE ApplicativeDo #-}
module Conferer.FromConfig.Warp where

import qualified Data.Text as Text
import Data.Dynamic
import Data.String (fromString)

import Conferer.FromConfig

import Network.Wai.Handler.Warp
import Network.Wai.Handler.Warp.Internal

instance FromConfig HostPreference where
  fromConfig = fetchFromConfigShownWith show (Just . fromString . Text.unpack)

instance FromConfig ProxyProtocol where
  fromConfig = fetchFromConfigShownWith showProxyProtocol $
    (\case
      "proxyprotocolnone" -> Just ProxyProtocolNone
      "none" -> Just ProxyProtocolNone
      "proxyprotocolrequired" -> Just ProxyProtocolRequired
      "required" -> Just ProxyProtocolRequired
      "proxyprotocoloptional" -> Just ProxyProtocolOptional
      "optional" -> Just ProxyProtocolOptional
      _ -> Nothing
    ) . Text.toLower
    where
      showProxyProtocol = \case
        ProxyProtocolNone -> "none"
        ProxyProtocolRequired -> "required"
        ProxyProtocolOptional -> "optional"

#if MIN_VERSION_warp(3,4,11)
deriving via (NotUserConfigurable Counter) instance FromConfig Counter
#endif

instance DefaultConfig Settings where
  configDef = defaultSettings

-- | Deconstruct a 'Settings' into a many key/dynamic pairs to
-- provide valid defaults for downstream 'fetchFromConfig'
deconstructSettingsToDefaults :: Settings -> [(Key, Dynamic)]
deconstructSettingsToDefaults Settings{..} =
  [ ("port", toDyn settingsPort)
  , ("host", toDyn settingsHost)
  , ("onException", toDyn settingsOnException)
  , ("onExceptionResponse", toDyn settingsOnExceptionResponse)
  , ("onOpen", toDyn settingsOnOpen)
  , ("onClose", toDyn settingsOnClose)
  , ("timeout", toDyn settingsTimeout)
  , ("manager", toDyn settingsManager)
  , ("fdCacheDuration", toDyn settingsFdCacheDuration)
  , ("fileInfoCacheDuration", toDyn settingsFileInfoCacheDuration)
  , ("beforeMainLoop", toDyn settingsBeforeMainLoop)
#if MIN_VERSION_warp(3,0,4)
  , ("fork", toDyn $ ForkSettings settingsFork)
#endif
#if MIN_VERSION_warp(3,3,23)
  , ("accept", toDyn settingsAccept)
#endif
#if MIN_VERSION_warp(2,0,3)
  , ("noParsePath", toDyn settingsNoParsePath)
#endif
#if MIN_VERSION_warp(3,0,1)
  , ("installShutdownHandler", toDyn settingsInstallShutdownHandler)
#endif
#if MIN_VERSION_warp(3,0,2)
  , ("serverName", toDyn settingsServerName)
#endif
#if MIN_VERSION_warp(3,0,3)
  , ("maximumBodyFlush", toDyn settingsMaximumBodyFlush)
#endif
#if MIN_VERSION_warp(3,0,5)
  , ("proxyProtocol", toDyn settingsProxyProtocol)
#endif
#if MIN_VERSION_warp(3,1,2)
  , ("slowlorisSize", toDyn settingsSlowlorisSize)
#endif
#if MIN_VERSION_warp(3,1,7)
  , ("http2Enabled", toDyn settingsHTTP2Enabled)
#endif
#if MIN_VERSION_warp(3,1,10)
  , ("logger", toDyn settingsLogger)
#endif
#if MIN_VERSION_warp(3,2,7)
  , ("serverPushLogger", toDyn settingsServerPushLogger)
#endif
#if MIN_VERSION_warp(3,2,8)
  , ("gracefulShutdownTimeout", toDyn settingsGracefulShutdownTimeout)
#endif
#if MIN_VERSION_warp(3,3,5)
  , ("gracefulCloseTimeout1", toDyn settingsGracefulCloseTimeout1)
  , ("gracefulCloseTimeout2", toDyn settingsGracefulCloseTimeout2)
#endif
#if MIN_VERSION_warp(3,3,8)
  , ("maxTotalHeaderLength", toDyn settingsMaxTotalHeaderLength)
#endif
#if MIN_VERSION_warp(3,3,11)
  , ("altSvc", toDyn settingsAltSvc)
#endif
#if MIN_VERSION_warp(3,3,22)
  , ("maxBuilderResponseBufferSize", toDyn settingsMaxBuilderResponseBufferSize)
#endif
#if MIN_VERSION_warp(3,4,11)
  , ("connectionCounter", toDyn settingsConnectionCounter)
#endif
#if MIN_VERSION_warp(3,4,13)
  , ("serverState", toDyn settingsServerState)
#endif
#if MIN_VERSION_warp(3,4,16)
  , ("onConnectionException", toDyn settingsOnConnectionException)
#endif
#if MIN_VERSION_warp(3,4,21)
  , ("unsafeClose", toDyn settingsUnsafeClose)
#endif
  ]

-- | Newtype wrapper for the 'settingsFork' value that has too much polymorphism
-- to be typeable
newtype ForkSettings = ForkSettings (((forall a. IO a -> IO a) -> IO ()) -> IO ())

instance FromConfig Settings where
  fromConfig = withDefaults deconstructSettingsToDefaults $ do
    settingsPort <- field "port" "Port to listen on"
    settingsHost <- field "host" "Which host to bind, it can be a hostname or: *, *4, !4, *6, !6"
    settingsOnException <- internalField "onException"
    settingsOnExceptionResponse <- internalField "onExceptionResponse"
    settingsOnOpen <- internalField "onOpen"
    settingsOnClose <- internalField "onClose"
    settingsTimeout <- field "timeout" "Timeout value in seconds"
    settingsManager <- internalField "manager"
    settingsFdCacheDuration <- field "fdCacheDuration" "Cache duration of file descriptors in seconds, 0 to disable it"
    settingsFileInfoCacheDuration <- field "fileInfoCacheDuration" "Cache duration of file information in seconds, 0 to disable it"
    settingsBeforeMainLoop <- internalField "beforeMainLoop"
#if MIN_VERSION_warp(3,0,4)
    forkSettings <- internalField "fork"
#endif
#if MIN_VERSION_warp(3,3,23)
    settingsAccept <- internalField "accept"
#endif
#if MIN_VERSION_warp(2,0,3)
    settingsNoParsePath <- field "noParsePath" "Perform no parsing on the raw path, useful for writing http proxies"
#endif
#if MIN_VERSION_warp(3,0,1)
    settingsInstallShutdownHandler <- internalField "installShutdownHandler"
#endif
#if MIN_VERSION_warp(3,0,2)
    settingsServerName <- field "serverName" "Server name to use if the application does not set one"
#endif
#if MIN_VERSION_warp(3,0,3)
    settingsMaximumBodyFlush <- field "maximumBodyFlush" "Maximum number of bytes to flush from an unconsumed request body"
#endif
#if MIN_VERSION_warp(3,0,5)
    settingsProxyProtocol <- field "proxyProtocol" "Usage of the PROXY protocol: none, required or optional"
#endif
#if MIN_VERSION_warp(3,1,2)
    settingsSlowlorisSize <- field "slowlorisSize" "Size of bytes read to prevent Slowloris attacks"
#endif
#if MIN_VERSION_warp(3,1,7)
    settingsHTTP2Enabled <- field "http2Enabled" "Whether to enable HTTP2"
#endif
#if MIN_VERSION_warp(3,1,10)
    settingsLogger <- internalField "logger"
#endif
#if MIN_VERSION_warp(3,2,7)
    settingsServerPushLogger <- internalField "serverPushLogger"
#endif
#if MIN_VERSION_warp(3,2,8)
    settingsGracefulShutdownTimeout <- field "gracefulShutdownTimeout" "Limit in seconds to wait for a graceful shutdown"
#endif
#if MIN_VERSION_warp(3,3,5)
    settingsGracefulCloseTimeout1 <- field "gracefulCloseTimeout1" "Limit in milliseconds to wait for FIN on HTTP/1.x, 0 to close immediately"
    settingsGracefulCloseTimeout2 <- field "gracefulCloseTimeout2" "Limit in milliseconds to wait for FIN on HTTP/2, 0 to close immediately"
#endif
#if MIN_VERSION_warp(3,3,8)
    settingsMaxTotalHeaderLength <- field "maxTotalHeaderLength" "Maximum size of the headers when using HTTP/1.x"
#endif
#if MIN_VERSION_warp(3,3,11)
    settingsAltSvc <- field "altSvc" "Value for the header Alt-Svc (Alternative Services)"
#endif
#if MIN_VERSION_warp(3,3,22)
    settingsMaxBuilderResponseBufferSize <- field "maxBuilderResponseBufferSize" "Maximum size of the buffer for builder responses"
#endif
#if MIN_VERSION_warp(3,4,11)
    settingsConnectionCounter <- internalField "connectionCounter"
#endif
#if MIN_VERSION_warp(3,4,13)
    settingsServerState <- internalField "serverState"
#endif
#if MIN_VERSION_warp(3,4,16)
    settingsOnConnectionException <- internalField "onConnectionException"
#endif
#if MIN_VERSION_warp(3,4,21)
    settingsUnsafeClose <- field "unsafeClose" "Close connections skipping the IO manager, only safe if nothing uses the socket after that"
#endif
    pure Settings
      {
#if MIN_VERSION_warp(3,0,4)
        settingsFork = case forkSettings of ForkSettings f -> f
      ,
#endif
        ..
      }
