-- |
-- Copyright: (c) 2019 Lucas David Traverso
-- License: MPL-2.0
-- Maintainer: Lucas David Traverso <lucas6246@gmail.com>
-- Stability: unstable
-- Portability: portable
--
-- Internal module providing FromConfig functionality
{-# OPTIONS_GHC -Wno-redundant-constraints #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE AllowAmbiguousTypes #-}

module Conferer.FromConfig.Internal
  ( module Conferer.FromConfig.Internal
  , NotUserConfigurable(..)
  , unwrapNotConfigurable
  , OverrideFromConfig(..)
  ) where

import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Char as Char
import Data.Dynamic
import Data.Function ((&))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.String (IsString(..))
import Data.Typeable
import GHC.Generics
import GHC.Records (HasField)
import GHC.TypeLits (KnownSymbol, symbolVal)
import qualified System.FilePath as FilePath
import Text.Read (readMaybe)

import Conferer.Config.Internal
import Conferer.Config.Internal.Types
import Conferer.Fetch.Internal
import Conferer.Key

-- | The typeclass for defining the way to get values from a 'Config', hiding the
-- 'Text' based nature of the 'Conferer.Source.Source's and parse whatever value
-- as the types sees fit
--
-- Some of these instances are provided in different packages to avoid the heavy
-- dependencies.
--
-- It provides a reasonable default using 'Generic's so most of the time user need
-- not to implement this typeclass.
class FromConfig a where
  -- | Description of how to read this type.
  --
  -- Some conventions:
  --
  -- * For any t it should hold that @fetchFromConfig k (config & addDefault k t) == t@
  -- meaning that a default on the same key with the right type should be used as a
  -- default and with no configuration that value should be returned
  --
  -- * Try desconstructing the value in as many keys as possible since is allows easier
  -- partial overriding.
  fromConfig :: Fetch a
  default fromConfig :: (Typeable a, Generic a, IntoDefaultsG (Rep a), FromConfigG (Rep a)) => Fetch a
  fromConfig =
    withDefaults (intoDefaultsG "" . from) $
      to <$> fromConfigG [ (name, text) | FieldDoc name text <- fieldDocs @a ]

  -- | Descriptions for the fields of a record, only used by the 'Generic' based
  -- 'fromConfig'.
  --
  -- > fieldDocs = [ doc @"appConfigSeed" "Seed for the random generator" ]
  fieldDocs :: [FieldDoc a]
  fieldDocs = []

-- | Description of a field of the record @a@, created using 'doc'
data FieldDoc a = FieldDoc String Text
  deriving (Show, Eq)

-- | Describe a field of a record, it doesn't compile if there is no such field.
doc :: forall name a field. (KnownSymbol name, HasField name a field) => Text -> FieldDoc a
doc = FieldDoc (symbolVal (Proxy @name))

-- | The way to read any type that implements 'FromConfig', to use it inside of
-- another 'Fetch'
fetched :: forall a. (FromConfig a, Typeable a) => Fetch a
fetched = Typed id fromConfig

-- | Read some key (relative to the current one), with a description for the user
field :: forall a. (FromConfig a, Typeable a) => Key -> Text -> Fetch a
field key description = At key (Just description) fetched

-- | Same as 'field' but its default is never shown to the user
secretField :: forall a. (FromConfig a, Typeable a) => Key -> Text -> Fetch a
secretField key description = hideDefaults $ field key description

-- | Same as 'field' but with a default, the ones in the 'Config' are preferred
fieldWithDefault :: forall a. (FromConfig a, Typeable a) => Key -> Text -> a -> Fetch a
fieldWithDefault key description value =
  FallbackDefaults [(key, toDyn value)] $ field key description

-- | Read some key (relative to the current one) that can only be set by the
-- programmer
internalField :: forall a. Typeable a => Key -> Fetch a
internalField key = At key Nothing $ Internal unwrapNotConfigurable

-- | Use the default for the whole value to provide defaults for its parts
withDefaults :: Typeable a => (a -> [(Key, Dynamic)]) -> Fetch a -> Fetch a
withDefaults = WithDefaults id

-- | Main function to get keys from a config.
--
-- In case of many problems it only throws the first one, to get all of them
-- use 'fetchResult'
fetchFromConfig :: forall a. (FromConfig a, Typeable a) => Key -> Config -> IO a
fetchFromConfig key config = do
  result <- fetchResult key config
  case resultValue result of
    Right a -> return a
    Left (problem :| _) -> throwProblem problem

-- | Same as 'fetchFromConfig' but it never throws because of the configuration,
-- it returns every problem and where each value came from.
fetchResult :: forall a. (FromConfig a, Typeable a) => Key -> Config -> IO (Result a)
fetchResult key config = runFetch key config fetched

-- | Utility only typeclass to smooth the naming differences between default values for
-- external library settings
--
-- This typeclass is not used internally it's only here for convinience for users
class DefaultConfig a where
  configDef :: a

instance Typeable a => FromConfig (NotUserConfigurable a) where
  fromConfig = Internal id

instance DefaultConfig a => DefaultConfig (NotUserConfigurable a) where
  configDef = NotUserConfigurable configDef

instance FromConfig () where
  fromConfig = pure ()

instance FromConfig String where
  fromConfig = fetchFromConfigShownWith show (Just . Text.unpack)

instance {-# OVERLAPPABLE #-} (Typeable a, FromConfig a) =>
    FromConfig [a] where
  fromConfig = ListOf id fetched

instance FromConfig Int where
  fromConfig = fetchFromConfigShownWith show (readMaybe . Text.unpack)

instance FromConfig Integer where
  fromConfig = fetchFromConfigShownWith show (readMaybe . Text.unpack)

instance FromConfig Float where
  fromConfig = fetchFromConfigShownWith show (readMaybe . Text.unpack)

instance FromConfig BS.ByteString where
  fromConfig = fetchFromConfigShownWith show (Just . Text.encodeUtf8)

instance FromConfig LBS.ByteString where
  fromConfig = fetchFromConfigShownWith show (Just . LBS.fromStrict . Text.encodeUtf8)

instance forall a. (Typeable a, FromConfig a) => FromConfig (Maybe a) where
  fromConfig = Optional id fetched

instance FromConfig Text where
  fromConfig = fetchFromConfigShownWith show Just

instance FromConfig Bool where
  fromConfig = fetchFromConfigShownWith show parseBool

-- | A newtype wrapper for a 'FilePath' to allow implementing 'FromConfig'
-- with something better than just a 'String'
newtype File =
  File FilePath
  deriving (Show, Eq, Ord, Read)

-- | Unpack the 'FilePath' from a 'File'
unFile :: File -> FilePath
unFile (File f) = f

instance IsString File where
  fromString s = File s

instance FromConfig File where
  fromConfig =
    withDefaults (\(File path) -> [("", toDyn path)]) $
    Require id $
      buildPath
        <$> fetched
        <*> field "extension" "Replace the extension of the path"
        <*> field "dirname" "Replace the directory of the path"
        <*> field "basename" "Replace the file name of the path, keeping its extension"
        <*> field "filename" "Replace the file name of the path"
    where
      buildPath filepath extension dirname basename filename =
        let
          path =
            applyIfPresent FilePath.replaceDirectory dirname
            $ applyIfPresent FilePath.replaceBaseName basename
            $ applyIfPresent FilePath.replaceExtension extension
            $ applyIfPresent FilePath.replaceFileName filename
            $ fromMaybe "" filepath
        in if FilePath.isValid path then Just (File path) else Nothing
      applyIfPresent :: (FilePath -> String -> FilePath) -> Maybe String -> FilePath -> FilePath
      applyIfPresent f maybeComponent path =
        maybe path (f path) maybeComponent

-- | Helper function to parse a 'Bool' from 'Text'
parseBool :: Text -> Maybe Bool
parseBool text =
  case Text.toLower text of
    "false" -> pure False
    "f" -> pure False
    "no" -> pure False
    "n" -> pure False
    "0" -> pure False

    "true" -> pure True
    "t" -> pure True
    "yes" -> pure True
    "y" -> pure True
    "1" -> pure True
    _ -> Nothing

-- | Helper function to implement 'fromConfig' using the 'Read' instance
fetchFromConfigByRead :: (Typeable a, Read a) => Fetch a
fetchFromConfigByRead = fetchFromConfigWith (readMaybe . Text.unpack)

-- | Helper function to implement 'fromConfig' using the 'IsString' instance
fetchFromConfigByIsString :: (Typeable a, IsString a) => Fetch a
fetchFromConfigByIsString = fetchFromConfigWith (Just . fromString . Text.unpack)

-- | Helper function to implement 'fromConfig' using some parsing function
fetchFromConfigWith :: forall a. Typeable a => (Text -> Maybe a) -> Fetch a
fetchFromConfigWith = Value id Nothing

-- | Same as 'fetchFromConfigWith' but it can also show the default to the user
fetchFromConfigShownWith :: forall a. Typeable a => (a -> String) -> (Text -> Maybe a) -> Fetch a
fetchFromConfigShownWith render = Value id (Just $ Text.pack . render)

-- | Helper function does the plumbing of desconstructing a default into smaller
-- defaults, which is usefull for nested 'fetchFromConfig'.
addDefaultsAfterDeconstructingToDefaults
  :: forall a.
  Typeable a =>
  -- | Function to deconstruct the value
  (a -> [(Key, Dynamic)]) ->
  -- | Key where to look for the value
  Key ->
  -- | The config
  Config ->
  IO Config
addDefaultsAfterDeconstructingToDefaults destructureValue key config = do
  case getKeyFromDefaults @a key config of
    FoundInDefaults value _ -> do
      let newDefaults =
            ((\(k, d) -> (key /. k, d)) <$> destructureValue value)
      return $
        addDefaults newDefaults config
    _ -> do
      return config

-- | Helper function to override the fetching function for a certain key.
--
-- This function creates a 'Dynamic' that when added to the defaults allows
-- overriding the default 'FromConfig' instance.
overrideFetch :: forall a. Typeable a => (Key -> Config -> IO a) -> Dynamic
overrideFetch f =
  toDyn @(OverrideFromConfig a) $ OverrideFromConfig f

-- | Same as 'fetchFromConfig' using the root key
fetchFromRootConfig :: forall a. (FromConfig a, Typeable a) => Config -> IO a
fetchFromRootConfig =
  fetchFromConfig ""

-- | Same as 'fetchFromConfig' but adding a user defined default before 'fetchFromConfig'ing
-- so it doesn't throw a MissingKeyError
fetchFromConfigWithDefault :: forall a. (Typeable a, FromConfig a) => Config -> Key -> a -> IO a
fetchFromConfigWithDefault config key configDefault =
  fetchFromConfig key (config & addDefault key configDefault)

-- | Same as 'fetchFromConfigWithDefault' using the root key
fetchFromRootConfigWithDefault :: forall a. (Typeable a, FromConfig a) => Config -> a -> IO a
fetchFromRootConfigWithDefault config configDefault =
  fetchFromRootConfig (config & addDefault "" configDefault)

-- | Get the key for a field, removing the name of the constructor if it's used
-- as a prefix
fieldKey :: String -> String -> Key
fieldKey constructorName selectorName =
  fromText $
    case Text.stripPrefix prefix fieldName of
      Just stripped -> lowerFirst stripped
      Nothing -> fromMaybe fieldName $ Text.stripPrefix underscorePrefix fieldName
  where
    fieldName = Text.pack selectorName
    prefix = lowerFirst $ Text.pack constructorName
    underscorePrefix = Text.concat ["_", prefix, "_"]
    lowerFirst t = case Text.uncons t of
      Just (c, ts) -> Text.cons (Char.toLower c) ts
      Nothing -> t

-- | Purely 'Generic's machinery, ignore...
--
-- The parameter has the descriptions by field name
class FromConfigG f where
  fromConfigG :: [(String, Text)] -> Fetch (f a)

instance FromConfigG inner =>
    FromConfigG (D1 metadata inner) where
  fromConfigG docs = M1 <$> fromConfigG docs

instance (FromConfigWithConNameG inner, Constructor constructor) =>
    FromConfigG (C1 constructor inner) where
  fromConfigG docs =
    M1 <$> fromConfigWithConNameG @inner (conName @constructor undefined) docs

-- | Purely 'Generic's machinery, ignore...
class FromConfigWithConNameG f where
  fromConfigWithConNameG :: String -> [(String, Text)] -> Fetch (f a)

instance (FromConfigWithConNameG left, FromConfigWithConNameG right) =>
    FromConfigWithConNameG (left :*: right) where
  fromConfigWithConNameG s docs =
    (:*:)
      <$> fromConfigWithConNameG @left s docs
      <*> fromConfigWithConNameG @right s docs

instance (FromConfigG inner, Selector selector) =>
    FromConfigWithConNameG (S1 selector inner) where
  fromConfigWithConNameG s docs =
    let name = selName @selector undefined
    in At (fieldKey s name) (lookup name docs) $ M1 <$> fromConfigG @inner []

instance (FromConfig inner, Typeable inner) => FromConfigG (Rec0 inner) where
  fromConfigG _docs = K1 <$> fetched @inner

-- | Purely 'Generic's machinery, ignore...
class IntoDefaultsG f where
  intoDefaultsG :: Key -> f a -> [(Key, Dynamic)]

instance IntoDefaultsG inner =>
    IntoDefaultsG (D1 metadata inner) where
  intoDefaultsG key (M1 inner) =
    intoDefaultsG key inner

instance (IntoDefaultsWithConNameG inner, Constructor constructor) =>
    IntoDefaultsG (C1 constructor inner) where
  intoDefaultsG key (M1 inner) =
    intoDefaultsWithConNameG @inner (conName @constructor undefined) key inner

-- | Purely 'Generic's machinery, ignore...
class IntoDefaultsWithConNameG f where
  intoDefaultsWithConNameG :: String -> Key -> f a -> [(Key, Dynamic)]

instance (IntoDefaultsWithConNameG left, IntoDefaultsWithConNameG right) =>
    IntoDefaultsWithConNameG (left :*: right) where
  intoDefaultsWithConNameG s key (left :*: right) = do
    intoDefaultsWithConNameG @left s key left
    ++
    intoDefaultsWithConNameG @right s key right

instance (IntoDefaultsG inner, Selector selector) =>
    IntoDefaultsWithConNameG (S1 selector inner) where
  intoDefaultsWithConNameG s key (M1 inner) =
    intoDefaultsG @inner (key /. fieldKey s (selName @selector undefined)) inner

instance (Typeable inner) => IntoDefaultsG (Rec0 inner) where
  intoDefaultsG key (K1 inner) = do
    [(key, toDyn inner)]
