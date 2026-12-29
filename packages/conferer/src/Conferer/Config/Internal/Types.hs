-- |
-- Copyright: (c) 2019 Lucas David Traverso
-- License: MPL-2.0
-- Maintainer: Lucas David Traverso <lucas6246@gmail.com>
-- Stability: unstable
-- Portability: portable
--
-- Core types for Config (here because of depedency cycles)
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE StandaloneDeriving #-}
module Conferer.Config.Internal.Types where

import Data.Map (Map)
import Conferer.Key (Key)
import Conferer.Fetch.Internal.Types (Entry, Schema)
import Data.Dynamic ( Dynamic )
import Conferer.Source.Internal (Source)
import Data.Text (Text)
import Data.Void
import Data.Kind

-- | This type acts as the entry point for most of the library, it's main purpouse
--   is to expose a uniform interface into multiple configuration sources (such as
--   env vars, cli args, and many others including use defined ones using the
--   'Source' interface)
data Config =
  Config
  { configSources :: [Source]
  , configDefaults :: Map Key [Dynamic]
  , configKeyMappings :: [(Key, Key)]
  , configDeclarations :: [Declaration]
  -- ^ Keys used by something other than the main type of the program
  }

instance Show Config where
  show _ = "Config"

instance Eq Config where
  _ == _ = True

-- | Result of a key lookup in a 'Config'
--
-- This is indexed by 'LookupTarget' to indicate where we are looking for values
-- and some invariants (if you look for defaults you'll never get things from a
-- 'Source)
--
-- Possible valures are:
--   * 'BothSourcesAndDefaults' a: All constructors are possible, type parameter
--       indicates the type of the default to look for.
--   * 'OnlyDefaultsAs' a: 'FoundInSources' constructor is not possible, type
--       parameter indicates the type of the default to look for
--   * 'OnlySources': 'FoundInDefaults' constructor is not possible, type of
--       of the result is always 'Text'
data KeyLookupResult lookupTarget
  = MissingKey () [Key]
  | FoundInSources (SourcesResultType lookupTarget) Int Key
  | FoundInDefaults (DefaultsResultType lookupTarget) Key

-- | Target of a lookup that the 'KeyLookupResult' is parameterized on
-- to indicate where the value was looked for in.
data LookupTarget a
 = BothSourcesAndDefaults a
 -- ^ Look in both Sources and defaults (this is the most common)
 -- its type parameter indicates the type of the default
 | OnlySources
 -- ^ Look only in the defaults ('FoundInDefaults' is not possible)
 | OnlyDefaultsAs a
 -- ^ Look only in the sources ('FoundInSources' is not possible)
 -- its type parameter indicates the type of the default

-- | Modifier type family for the 'FoundInSources' constructor.
type family SourcesResultType (a :: LookupTarget Type) where
  SourcesResultType ('BothSourcesAndDefaults a) = Text
  SourcesResultType 'OnlySources = Text
  SourcesResultType ('OnlyDefaultsAs _) = Void

-- | Modifier type family for the 'FoundInDefaults' constructor.
type family DefaultsResultType (a :: LookupTarget Type) where
  DefaultsResultType ('BothSourcesAndDefaults a) = a
  DefaultsResultType 'OnlySources = Void
  DefaultsResultType ('OnlyDefaultsAs a) = a

deriving instance
    ( Eq b, b ~ DefaultsResultType lookupTarget
    , Eq c, c ~ SourcesResultType lookupTarget
    )
  => Eq (KeyLookupResult lookupTarget)

deriving instance
    ( Show b, b ~ DefaultsResultType lookupTarget
    , Show c, c ~ SourcesResultType lookupTarget
    )
  => Show (KeyLookupResult lookupTarget)

-- | Keys that are used outside of the main type of the program, so there is no
-- other way of knowing about them.
data Declaration = Declaration
  { declarationSchemas :: ~[Schema]
  , declarationEntries :: Config -> IO [Entry]
  -- ^ Where the values for these keys come from
  , declarationSourceIndex :: Maybe Int
  -- ^ When it was used to create a 'Source' this is the index of that 'Source',
  -- which only sees the values of the ones before it.
  }
