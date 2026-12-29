-- |
-- Copyright: (c) 2026 Lucas David Traverso
-- License: MPL-2.0
-- Maintainer: Lucas David Traverso <lucas6246@gmail.com>
-- Stability: unstable
-- Portability: portable
--
-- Types that describe the keys and what happened when reading them (here
-- because of dependency cycles)
module Conferer.Fetch.Internal.Types where

import Data.Text (Text)
import Data.Typeable (TypeRep)

import Conferer.Key (Key)

-- | What's known about a 'Key' without looking at any 'Config'
data Schema = Schema
  { schemaKey :: Key
  , schemaType :: TypeRep
  , schemaDescription :: Maybe Text
  , schemaKind :: SchemaKind
  , schemaOptional :: Bool
  , schemaOnlyIf :: Maybe (Key, Text)
  -- ^ This key is only used when that other key has that value
  , schemaChildren :: ~[Schema]
  -- ^ Lazy since it's infinite for recursive types
  }

-- | The way a 'Key' is used
data SchemaKind
  = SingleValue
  | Group
  | List
  | Choice [Text]
  | Unknown
  -- ^ It uses 'opaque', so there may be more keys that we can't see
  deriving (Show, Eq)

-- | Where did the value for a 'Key' come from
data Origin
  = FromSource Int Key
  -- ^ Index of the source and the key that was actually found, which may be a
  -- different one because of key mappings
  | FromDefault (Maybe Text)
  | DerivedFrom Key
  | Unset
  -- ^ There is no value but that's ok
  | Missing
  | Invalid Int Key
  | NotApplicable
  -- ^ Part of a 'oneOf' option that wasn't chosen
  | ReadByOpaque
  deriving (Show, Eq)

-- | Record of a 'Key' that was read while running a 'Fetch'
data Entry = Entry
  { entryKey :: Key
  , entryType :: TypeRep
  , entryOrigin :: Origin
  } deriving (Show, Eq)
