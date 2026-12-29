-- |
-- Copyright: (c) 2019 Lucas David Traverso
-- License: MPL-2.0
-- Maintainer: Lucas David Traverso <lucas6246@gmail.com>
-- Stability: stable
-- Portability: portable
--
-- FromConfig instance for snap
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}
module Conferer.FromConfig.Snap where

import Conferer.FromConfig

import Data.Data (Typeable)
import Data.Dynamic (toDyn, Dynamic)
import Data.Text (unpack, toLower)

import qualified Snap.Core as Snap
import qualified Snap.Http.Server.Config as Snap
import qualified Snap.Internal.Http.Server.Config as Snap

instance FromConfig Snap.ConfigLog where
  fromConfig =
    fetchFromConfigWith $
      (\case
        "nolog" -> pure Snap.ConfigNoLog
        "none" -> pure Snap.ConfigNoLog
        "no" -> pure Snap.ConfigNoLog
        "false" -> pure Snap.ConfigNoLog
        t -> pure $ Snap.ConfigFileLog $ unpack t
      ) . toLower

instance FromConfig Snap.ProxyType where
  fromConfig =
    fetchFromConfigWith $
      (\case
        "noproxy" -> pure Snap.NoProxy
        "none" -> pure Snap.NoProxy
        "false" -> pure Snap.NoProxy

        "haproxy" -> pure Snap.HaProxy
        "ha" -> pure Snap.HaProxy

        "xforwardedfor" -> pure Snap.X_Forwarded_For
        "forwarded" -> pure Snap.X_Forwarded_For
        "x-forwarded-for" -> pure Snap.X_Forwarded_For
        "x_forwarded_for" -> pure Snap.X_Forwarded_For
        _ -> Nothing
      ) . toLower

instance (Snap.MonadSnap m) => DefaultConfig (Snap.Config m a) where
  configDef = Snap.defaultConfig

-- | Deconstruct a 'Snap.Config' into a many key/dynamic pairs to
-- provide valid defaults for downstream 'fetchFromConfig'
desconstructSnapConfigToDefaults :: (Typeable a, Typeable m) => Snap.Config m a -> [(Key, Dynamic)]
desconstructSnapConfigToDefaults Snap.Config{..} =
  [ ("defaultTimeout", toDyn defaultTimeout)
  , ("accessLog", toDyn accessLog)
  , ("bind", toDyn bind)
  , ("compression", toDyn compression)
  , ("errorLog", toDyn errorLog)
  , ("hostname", toDyn hostname)
  , ("locale", toDyn locale)
  , ("port", toDyn port)
  , ("proxyType", toDyn proxyType)
  , ("sslBind", toDyn sslbind)
  , ("sslCert", toDyn sslcert)
  , ("sslKey", toDyn sslkey)
  , ("sslChainCert", toDyn sslchaincert)
  , ("sslPort", toDyn sslport)
  , ("verbose", toDyn verbose)
  , ("unixSocket", toDyn unixsocket)
  , ("unixSocketAccessMode", toDyn unixaccessmode)
  , ("errorHandler", toDyn $ NotUserConfigurable <$> errorHandler)
  , ("startupHook", toDyn $ NotUserConfigurable <$> startupHook)
  , ("other", toDyn other)
  ]

instance forall a m. (FromConfig a, Typeable a, Snap.MonadSnap m, Typeable m) => FromConfig (Snap.Config m a) where
  fromConfig = withDefaults desconstructSnapConfigToDefaults $ do
    defaultTimeout <- field "defaultTimeout" "Timeout of the requests in seconds"
    accessLog <- field "accessLog" "File for the access log, or none to disable it"
    bind <- field "bind" "Address to bind to for http"
    compression <- field "compression" "Whether to compress the responses"
    errorLog <- field "errorLog" "File for the error log, or none to disable it"
    hostname <- field "hostname" "Name of the server"
    locale <- field "locale" "Locale to use"
    port <- field "port" "Port to listen on for http"
    proxyType <- field "proxyType" "Kind of proxy in front of the server: none, haproxy or x-forwarded-for"
    sslbind <- field "sslBind" "Address to bind to for https"
    sslcert <- field "sslCert" "Path of the ssl certificate"
    sslkey <- field "sslKey" "Path of the ssl private key"
    sslchaincert <- field "sslChainCert" "Whether the ssl certificate file has the complete chain"
    sslport <- field "sslPort" "Port to listen on for https"
    verbose <- field "verbose" "Whether to write server status updates to stderr"
    unixsocket <- field "unixSocket" "Absolute path of the unix socket to listen on"
    unixaccessmode <- field "unixSocketAccessMode" "Access mode of the unix socket"
    errorHandler <- fmap unwrapNotConfigurable <$> field "errorHandler" "Only configurable by the programmer"
    startupHook <- fmap unwrapNotConfigurable <$> field "startupHook" "Only configurable by the programmer"
    other <- field @(Maybe a) "other" "Configuration of the application"
    pure Snap.Config{..}
