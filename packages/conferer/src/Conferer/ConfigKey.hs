-- |
-- Copyright: (c) 2026 Lucas David Traverso
-- License: MPL-2.0
-- Maintainer: Lucas David Traverso <lucas6246@gmail.com>
-- Stability: stable
-- Portability: portable
--
-- Keys that are used outside of the main type of the program. Declaring them
-- allows showing them to the user along with the rest.
{-# LANGUAGE TypeApplications #-}
module Conferer.ConfigKey
  ( ConfigKey(..)
  , configKey
  , declare
  , declareSubtree
  , fetchDeclared
  , UndeclaredKey(..)
  ) where

import Control.Exception
import Control.Monad (unless)
import Data.Function ((&))
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Typeable

import Conferer.Config.Internal
import Conferer.Config.Internal.Types
import Conferer.Fetch.Internal
import Conferer.FromConfig.Internal
import Conferer.Key

-- | A key with everything that's needed to read it
data ConfigKey a = ConfigKey
  { configKeyKey :: Key
  , configKeyDescription :: Text
  , configKeyDefault :: a
  }

-- | Create a 'ConfigKey' from its key, description and default
configKey :: Key -> Text -> a -> ConfigKey a
configKey = ConfigKey

-- | Exception for when the programmer forgot to 'declare' a key
newtype UndeclaredKey = UndeclaredKey Key
  deriving (Eq)

instance Show UndeclaredKey where
  show (UndeclaredKey key) =
    "The key '" ++ showKey key ++ "' was used without declaring it, \
    \this is a bug in the program: use 'declare' when creating the config"

instance Exception UndeclaredKey

-- | Tell conferer that the program uses this key
declare :: forall a. (FromConfig a, Typeable a) => ConfigKey a -> Config -> Config
declare ConfigKey {..} =
  addDeclaration $ Declaration
    { declarationSchemas = describeKeys "" fetchKey
    , declarationEntries = \config ->
        resultEntries <$>
          runFetch "" (config & addDefault configKeyKey configKeyDefault) fetchKey
    , declarationSourceIndex = Nothing
    }
  where
    fetchKey = field @a configKeyKey configKeyDescription

-- | Tell conferer that the program uses keys inside of this one, but that they
-- are only known while running
declareSubtree :: Key -> Text -> Config -> Config
declareSubtree key description =
  addDeclaration $ Declaration
    { declarationSchemas =
        [ Schema
          { schemaKey = key
          , schemaType = typeRep (Proxy @())
          , schemaDescription = Just description
          , schemaKind = Unknown
          , schemaOptional = True
          , schemaOnlyIf = Nothing
          , schemaChildren = []
          }
        ]
    , declarationEntries = const $ return []
    , declarationSourceIndex = Nothing
    }

-- | Read a key that was previously declared using 'declare'
fetchDeclared :: (FromConfig a, Typeable a) => Config -> ConfigKey a -> IO a
fetchDeclared config ConfigKey {..} = do
  let
    declaredKeys =
      [ schemaKey schema
      | declaration <- configDeclarations config
      , isNothing $ declarationSourceIndex declaration
      , schema <- declarationSchemas declaration
      ]
  unless (configKeyKey `elem` declaredKeys) $
    throwIO $ UndeclaredKey configKeyKey
  fetchFromConfigWithDefault config configKeyKey configKeyDefault

addDeclaration :: Declaration -> Config -> Config
addDeclaration declaration config =
  config { configDeclarations = configDeclarations config ++ [declaration] }
