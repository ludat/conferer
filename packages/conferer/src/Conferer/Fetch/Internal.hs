-- |
-- Copyright: (c) 2026 Lucas David Traverso
-- License: MPL-2.0
-- Maintainer: Lucas David Traverso <lucas6246@gmail.com>
-- Stability: unstable
-- Portability: portable
--
-- Internal module with 'Fetch': a description of what has to be read from a
-- 'Config' to build a value.
--
-- A 'Fetch' is plain data, it doesn't do anything by itself. There are two
-- ways of interpreting it:
--
-- * 'describeKeys' lists the keys it may use, it's pure and needs no 'Config'
-- * 'runFetch' reads the values and reports where each one came from
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE CPP #-}
module Conferer.Fetch.Internal
  ( module Conferer.Fetch.Internal
  , module Conferer.Fetch.Internal.Types
  ) where

import Control.Exception
import Data.Bifunctor (first)
import Data.Dynamic
import Data.Function ((&))
import Data.List (find, nub, sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Typeable

import Conferer.Config.Internal
import Conferer.Config.Internal.Types
import Conferer.Fetch.Internal.Types
import Conferer.FromConfig.Internal.Types
import Conferer.Key

-- | A description of how to read an @a@ from a 'Config'.
--
-- It's 'Applicative' but on purpose it's not a 'Monad': the keys must be known
-- without reading any value, otherwise we couldn't list them. For the cases
-- that seem to need one there are 'derivingFrom', 'oneOf' and, as a last
-- resort, 'opaque'.
--
-- Implementation notes:
--
-- * No constructor refines @a@ (that's why most have a function as first
--   parameter), otherwise its role would be nominal and newtype deriving of
--   'Conferer.FromConfig.FromConfig' would stop working.
--
-- * Inner 'Fetch's are lazy (@~@), otherwise recursive types would loop.
data Fetch a where
  Pure :: a -> Fetch a
  Ap :: ~(Fetch (b -> a)) -> ~(Fetch b) -> Fetch a
  -- | Read a single value from the current key
  Value :: Typeable b => (b -> a) -> Maybe (b -> Text) -> (Text -> Maybe b) -> Fetch a
  -- | Get a value that only the programmer can set
  Internal :: Typeable b => (NotUserConfigurable b -> a) -> Fetch a
  -- | Move to a key inside of the current one
  At :: Key -> Maybe Text -> ~(Fetch a) -> Fetch a
  -- | A value with its own type, which allows overriding how it's read
  Typed :: Typeable b => (b -> a) -> ~(Fetch b) -> Fetch a
  -- | Split the default for the whole value into defaults for its parts
  WithDefaults :: Typeable b => (b -> a) -> (b -> [(Key, Dynamic)]) -> ~(Fetch b) -> Fetch a
  -- | Provide defaults that are only used if there are no others
  FallbackDefaults :: [(Key, Dynamic)] -> ~(Fetch a) -> Fetch a
  -- | Use the value of a key to calculate defaults for the inner 'Fetch'
  Deriving :: Key -> ~(Fetch (Maybe b)) -> (b -> [(Key, Dynamic)]) -> ~(Fetch a) -> Fetch a
  Optional :: Typeable b => (Maybe b -> a) -> ~(Fetch b) -> Fetch a
  Require :: Typeable b => (b -> a) -> ~(Fetch (Maybe b)) -> Fetch a
  ListOf :: Typeable b => ([b] -> a) -> ~(Fetch b) -> Fetch a
  -- | Give access to where the values came from
  WithEntries :: ([Entry] -> b -> a) -> ~(Fetch b) -> Fetch a
  -- | Choose a 'Fetch' using the value of a key
  OneOf :: Key -> [(Text, Fetch a)] -> Fetch a
  Opaque :: Typeable b => (b -> a) -> (Key -> Config -> IO b) -> Fetch a

instance Functor Fetch where
  fmap f = \case
    Pure a -> Pure (f a)
    Ap g a -> Ap (fmap (f .) g) a
    Value out render parse -> Value (f . out) render parse
    Internal out -> Internal (f . out)
    At key description inner -> At key description (fmap f inner)
    Typed out inner -> Typed (f . out) inner
    WithDefaults out split inner -> WithDefaults (f . out) split inner
    FallbackDefaults defaults inner -> FallbackDefaults defaults (fmap f inner)
    Deriving key source split inner -> Deriving key source split (fmap f inner)
    Optional out inner -> Optional (f . out) inner
    Require out inner -> Require (f . out) inner
    ListOf out inner -> ListOf (f . out) inner
    WithEntries out inner -> WithEntries (\entries -> f . out entries) inner
    OneOf key options -> OneOf key (fmap (fmap (fmap f)) options)
    Opaque out action -> Opaque (f . out) action

instance Applicative Fetch where
  pure = Pure
  (<*>) = Ap

-- | Newtype used to provide a 'Conferer.FromConfig.FromConfig' instance for
-- things that can have defaults but are not user configurable
newtype NotUserConfigurable a
  = NotUserConfigurable a
  deriving (Show, Eq)

-- | Simple function to unwrap a 'NotUserConfigurable' inner value
unwrapNotConfigurable :: NotUserConfigurable a -> a
unwrapNotConfigurable (NotUserConfigurable a) = a

-- | Special type that's used internally to implement fromConfig
-- overriding.
data OverrideFromConfig a =
  OverrideFromConfig (Key -> Config -> IO a)

-- * Building a 'Fetch'

-- | Read an optional key, and when it's present use it to calculate defaults
-- for some of the keys of another 'Fetch'. The specific keys always win.
--
-- For example a database @url@ provides the defaults for @host@ and @port@.
derivingFrom ::
  Typeable b =>
  Key ->
  -- | Description of the key
  Text ->
  (Text -> Maybe b) ->
  -- | Defaults, relative to the current key
  (b -> [(Key, Dynamic)]) ->
  Fetch a ->
  Fetch a
derivingFrom key description parse split =
  Deriving key (At key (Just description) $ Optional id $ Value id Nothing parse) split

-- | Choose what to read depending on the value of a key. Only the chosen
-- option is read, but all of them are listed by 'describeKeys'.
oneOf :: Key -> [(Text, Fetch a)] -> Fetch a
oneOf = OneOf

-- | Escape hatch to use arbitrary code, conferer can't know anything about the
-- keys it uses so prefer anything else.
opaque :: Typeable a => (Key -> Config -> IO a) -> Fetch a
opaque = Opaque id

-- | Never show the defaults to the user, because they may be secrets
hideDefaults :: Fetch a -> Fetch a
hideDefaults = \case
  Pure a -> Pure a
  Ap f a -> Ap (hideDefaults f) (hideDefaults a)
  Value out _ parse -> Value out Nothing parse
  Internal out -> Internal out
  At key description inner -> At key description $ hideDefaults inner
  Typed out inner -> Typed out $ hideDefaults inner
  WithDefaults out split inner -> WithDefaults out split $ hideDefaults inner
  FallbackDefaults defaults inner -> FallbackDefaults defaults $ hideDefaults inner
  Deriving key source split inner ->
    Deriving key (hideDefaults source) split (hideDefaults inner)
  Optional out inner -> Optional out $ hideDefaults inner
  Require out inner -> Require out $ hideDefaults inner
  ListOf out inner -> ListOf out $ hideDefaults inner
  WithEntries out inner -> WithEntries out $ hideDefaults inner
  OneOf key options -> OneOf key $ fmap (fmap hideDefaults) options
  Opaque out action -> Opaque out action

-- * Describing


-- | List the keys that a 'Fetch' may use when it's run on some 'Key'
describeKeys :: Key -> Fetch a -> [Schema]
describeKeys = go Nothing
  where
    leaf :: Maybe Text -> Key -> TypeRep -> SchemaKind -> [Schema] -> Schema
    leaf description key aType kind children = Schema
      { schemaKey = key
      , schemaType = aType
      , schemaDescription = description
      , schemaKind = kind
      , schemaOptional = False
      , schemaOnlyIf = Nothing
      , schemaChildren = children
      }

    go :: forall x. Maybe Text -> Key -> Fetch x -> [Schema]
    go description key = \case
      Pure _ -> []
      Ap f a -> go Nothing key f ++ go Nothing key a
      Value (_ :: b -> x) _ _ ->
        [leaf description key (typeRep (Proxy @b)) SingleValue []]
      Internal _ -> []
      At k innerDescription inner -> go innerDescription (key /. k) inner
      -- Being optional is already part of the schema, so there is no need to add
      -- another level only for the Maybe
      Typed _ inner@(Optional _ _) -> go description key inner
      Typed (_ :: b -> x) inner
        | isGroup inner ->
            [leaf description key (typeRep (Proxy @b)) Group $ go Nothing key inner]
        | otherwise -> go description key inner
      WithDefaults _ _ inner -> go description key inner
      FallbackDefaults _ inner -> go description key inner
      Deriving _ source _ inner -> go Nothing key source ++ go Nothing key inner
      Optional _ inner ->
        (\schema -> schema { schemaOptional = True }) <$> go description key inner
      Require _ inner -> go description key inner
      ListOf (_ :: [b] -> x) inner ->
        [ leaf description key (typeRep (Proxy @[b])) List $
            go Nothing (key /. "prototype") inner
        ]
      WithEntries _ inner -> go description key inner
      OneOf k options ->
        leaf description (key /. k) (typeRep (Proxy @Text)) (Choice $ fmap fst options) []
        : concatMap
            (\(name, option) ->
              (\schema -> schema { schemaOnlyIf = Just (key /. k, name) })
                <$> go Nothing key option)
            options
      Opaque (_ :: b -> x) _ ->
        [leaf description key (typeRep (Proxy @b)) Unknown []]

-- | Does this 'Fetch' use many keys, instead of just the current one?
--
-- It must not look inside of the keys, since recursive types never end.
isGroup :: Fetch a -> Bool
isGroup = \case
  Pure _ -> False
  Value {} -> False
  Internal _ -> False
  ListOf _ _ -> False
  Opaque _ _ -> False
  Typed _ inner -> isGroup inner
  WithDefaults _ _ inner -> isGroup inner
  Optional _ inner -> isGroup inner
  Require _ inner -> isGroup inner
  Ap _ _ -> True
  At {} -> True
  Deriving {} -> True
  WithEntries _ inner -> isGroup inner
  FallbackDefaults _ inner -> isGroup inner
  OneOf _ _ -> True

-- * Running


-- | Reasons why a value couldn't be fetched
data Problem
  = MissingProblem MissingRequiredKey
  | InvalidProblem ConfigParsingError
  deriving (Show, Eq)

-- | Result of running a 'Fetch': everything that was read, and either every
-- problem that was found or the value.
data Result a = Result
  { resultEntries :: [Entry]
  , resultValue :: Either (NonEmpty Problem) a
  } deriving (Show, Eq)

instance Functor Result where
  fmap f (Result entries value) = Result entries (fmap f value)

instance Applicative Result where
  pure = Result [] . Right
  Result entries1 value1 <*> Result entries2 value2 =
    Result (entries1 ++ entries2) $
      case (value1, value2) of
        (Right f, Right a) -> Right (f a)
        (Left p1, Left p2) -> Left (p1 <> p2)
        (Left p, _) -> Left p
        (_, Left p) -> Left p

-- | Throw a 'Problem' as the exception it represents
throwProblem :: Problem -> IO a
throwProblem = \case
  MissingProblem e -> throwIO e
  InvalidProblem e -> throwIO e

-- | Explain a 'Problem' to the user
displayProblem :: Problem -> String
displayProblem = \case
  MissingProblem e -> displayException e
  InvalidProblem e -> displayException e

-- | Read everything that a 'Fetch' needs from a 'Config'.
--
-- It doesn't stop on the first problem, so all of them can be reported at
-- once.
runFetch :: Key -> Config -> Fetch a -> IO (Result a)
runFetch = go []
  where
    -- The first parameter has the defaults that came from a 'Deriving' (first)
    -- and the key they were calculated from (second)
    go :: forall x. [(Key, Key)] -> Key -> Config -> Fetch x -> IO (Result x)
    go derived key config = \case
      Pure a -> return $ pure a
      Ap f a -> (<*>) <$> go derived key config f <*> go derived key config a

      Value out render parse ->
        fmap out <$> readValue derived key config render parse

      Internal out ->
        fmap out <$> readInternal key config

      At k _ inner -> go derived (key /. k) config inner

      Typed (out :: b -> x) inner ->
        case getKeyFromDefaults @(OverrideFromConfig b) key config of
          FoundInDefaults (OverrideFromConfig override) _ ->
            fmap out <$>
              runOpaque key (removeDefault @(OverrideFromConfig b) key config) override
          _ ->
            fmap out <$> go derived key config inner

      WithDefaults (out :: b -> x) split inner ->
        let
          innerConfig =
            case getKeyFromDefaults @b key config of
              FoundInDefaults value _ -> config & addDefaults (first (key /.) <$> split value)
              _ -> config
        in fmap out <$> go derived key innerConfig inner

      FallbackDefaults defaults inner ->
        let fallback = emptyConfig & addDefaults (first (key /.) <$> defaults)
        in go derived key
            config { configDefaults =
              Map.unionWith (++) (configDefaults config) (configDefaults fallback) }
            inner

      Deriving sourceKey source split inner -> do
        sourceResult <- go derived key config source
        let
          newDefaults =
            case resultValue sourceResult of
              Right (Just value) -> first (key /.) <$> split value
              _ -> []
          newDerived = fmap (\(k, _) -> (k, key /. sourceKey)) newDefaults
        innerResult <-
          go (newDerived ++ derived) key (config & addDefaults newDefaults) inner
        return $ sourceResult *> innerResult

      Optional (out :: Maybe b -> x) inner -> do
        let
          innerConfig =
            case getKeyFromDefaults @(Maybe b) key config of
              FoundInDefaults (Just value) _ -> config & addDefault key value
              _ -> config
        -- Without this check recursive types would never end
        shouldRun <-
          if alwaysEnds inner then return True else isPresent key innerConfig
        if not shouldRun
          then return $ Result [Entry key (typeRep (Proxy @b)) Unset] $ Right $ out Nothing
          else do
            Result entries value <- go derived key innerConfig inner
            return $ case value of
              Right a -> Result entries $ Right $ out $ Just a
              Left problems
                | all isMissing problems && not (any isFromSource entries) ->
                    Result (fmap missingToUnset entries) $ Right $ out Nothing
                | otherwise -> Result entries $ Left problems

      Require (out :: b -> x) inner -> do
        Result entries value <- go derived key config inner
        return $ Result entries $ case value of
          Right (Just a) -> Right $ out a
          Right Nothing -> Left $ missing @b [key] config
          Left problems -> Left problems

      ListOf out inner -> fmap out <$> runList derived key config inner

      WithEntries out inner -> do
        Result entries value <- go derived key config inner
        return $ Result entries $ out entries <$> value

      OneOf k options -> do
        let choiceKey = key /. k
            parseChoice text =
              find ((== Text.toLower text) . Text.toLower . fst) options
        choice <- getKey @Text choiceKey config
        let
          notChosen name =
            [ Entry (schemaKey schema) (schemaType schema) NotApplicable
            | (otherName, option) <- options
            , otherName /= name
            , schema <- describeKeys key option >>= flattenSchema
            ]
          entry = Entry choiceKey (typeRep (Proxy @Text))
          runChoice origin (name, option) = do
            result <- go derived key config option
            return $ Result (entry origin : notChosen name) (Right ()) *> result
        case choice of
          FoundInSources text index actualKey
            | Just option <- parseChoice text ->
                runChoice (FromSource index actualKey) option
            | otherwise ->
                return $ Result [entry $ Invalid index actualKey] $ Left $
                  InvalidProblem (configParsingError @Text actualKey text index config) :| []
          FoundInDefaults text _
            | Just option <- parseChoice text ->
                runChoice (FromDefault $ Just text) option
          _ ->
            return $ Result [entry Missing] $ Left $ missing @Text [choiceKey] config

      Opaque out action -> fmap out <$> runOpaque key config action

    runList ::
      forall b. Typeable b =>
      [(Key, Key)] -> Key -> Config -> Fetch b -> IO (Result [b])
    runList derived key config inner = do
      explicitKeys <-
        go derived (key /. "keys") config $ Optional id $ Value id (Just id) Just
      itemKeys <-
        case resultValue explicitKeys of
          Right (Just rawKeys) ->
            return $ Just $
              nub $ filter (/= "") $ mkKey . Text.unpack <$> Text.split (== ',') rawKeys
          _ -> do
            subkeys <- listSubkeys key config
            let
              items =
                sort
                . nub
                . filter (not . (`elem` ["prototype", "keys", "defaults"]))
                . mapMaybe (\k -> case rawKeyComponents <$> stripKeyPrefix key k of
                      Just (subkey:_) -> Just $ fromText subkey
                      _ -> Nothing)
                $ subkeys
            return $ if null items then Nothing else Just items
      let
        defaultItems = getKeyFromDefaults @[b] key config
        listEntry = Entry key (typeRep (Proxy @[b]))
      (explicitKeys *>) <$> case itemKeys of
        Nothing ->
          return $ case defaultItems of
            FoundInDefaults items foundKey ->
              Result [listEntry $ defaultOrigin derived foundKey Nothing] $ Right items
            MissingKey () keys ->
              Result [listEntry Missing] $ Left $ missing @String (fmap (/. "keys") keys) config
#if __GLASGOW_HASKELL__ < 808
            _ -> impossibleSource
#endif
        Just keys -> do
          let
            configWithDefaults =
              case defaultItems of
                FoundInDefaults items _ ->
                  config & addDefaults
                    [ (key /. "defaults" /. mkKey (show index), toDyn item)
                    | (index, item) <- zip [0 :: Integer ..] items
                    ]
                _ -> config
            runItem k =
              go derived (key /. k)
                (if (key /. "defaults") `isKeyPrefixOf` (key /. k)
                  then configWithDefaults
                  else configWithDefaults & addKeyMappings [(key /. k, key /. "prototype")])
                inner
          sequenceA <$> mapM runItem keys

-- | Read a single value, first from the sources and then from the defaults
readValue ::
  forall a. Typeable a =>
  [(Key, Key)] -> Key -> Config -> Maybe (a -> Text) -> (Text -> Maybe a) -> IO (Result a)
readValue derived key config render parse = do
  let entry = Entry key (typeRep (Proxy @a))
  getKey @a key config >>= \case
    MissingKey () keys ->
      return $ Result [entry Missing] $ Left $ missing @a keys config
    FoundInSources text index actualKey ->
      return $ case parse text of
        Just a -> Result [entry $ FromSource index actualKey] $ Right a
        Nothing ->
          Result [entry $ Invalid index actualKey] $ Left $
            InvalidProblem (configParsingError @a actualKey text index config) :| []
    FoundInDefaults a actualKey ->
      return $
        Result [entry $ defaultOrigin derived actualKey $ fmap ($ a) render] $ Right a

-- | Read a value that can only come from the defaults
readInternal ::
  forall a. Typeable a => Key -> Config -> IO (Result (NotUserConfigurable a))
readInternal key config =
  case getKeyFromDefaults @(OverrideFromConfig a) key config of
    FoundInDefaults (OverrideFromConfig override) _ ->
      (\result -> NotUserConfigurable <$> result { resultEntries = [] }) <$>
        runOpaque key (removeDefault @(OverrideFromConfig a) key config) override
    _ ->
      case getKeyFromDefaults @(NotUserConfigurable a) key config of
        FoundInDefaults a _ -> return $ pure a
        _ ->
          case getKeyFromDefaults @a key config of
            FoundInDefaults a _ -> return $ pure $ NotUserConfigurable a
            MissingKey () keys ->
              return $ Result [] $ Left $ missing @(NotUserConfigurable a) keys config
#if __GLASGOW_HASKELL__ < 808
            _ -> impossibleSource
#endif

-- | Run arbitrary code transforming conferer's exceptions into 'Problem's
runOpaque ::
  forall a. Typeable a => Key -> Config -> (Key -> Config -> IO a) -> IO (Result a)
runOpaque key config action = do
  value <-
    (Right <$> action key config)
      `catches`
        [ Handler $ \e -> return $ Left $ MissingProblem e :| []
        , Handler $ \e -> return $ Left $ InvalidProblem e :| []
        ]
  return $ Result [Entry key (typeRep (Proxy @a)) ReadByOpaque] value

-- | Create the 'Problem' for a value that wasn't found in any of these keys
missing :: forall a. Typeable a => [Key] -> Config -> NonEmpty Problem
missing keys config =
  MissingProblem (missingRequiredKeys @a keys config) :| []

-- | A missing value is fine for something optional, but an invalid one isn't
isMissing :: Problem -> Bool
isMissing = \case
  MissingProblem _ -> True
  InvalidProblem _ -> False

-- | Did the user provide this value? Defaults don't count.
isFromSource :: Entry -> Bool
isFromSource entry =
  case entryOrigin entry of
    FromSource _ _ -> True
    _ -> False

-- | Used when something missing ended up being optional
missingToUnset :: Entry -> Entry
missingToUnset entry =
  case entryOrigin entry of
    Missing -> entry { entryOrigin = Unset }
    _ -> entry

-- | Decide if a default was written by the programmer or calculated from the
-- value of another key.
defaultOrigin :: [(Key, Key)] -> Key -> Maybe Text -> Origin
defaultOrigin derived key rendered =
  case find ((`isKeyPrefixOf` key) . fst) derived of
    Just (_, sourceKey) -> DerivedFrom sourceKey
    Nothing -> FromDefault rendered

-- | Is there anything on this key or inside of it?
isPresent :: Key -> Config -> IO Bool
isPresent key config = do
  value <- getKeyFromSources key config
  subkeys <- listSubkeys key config
  let
    foundKey = case value of
      FoundInSources {} -> True
      _ -> False
    mappedKeys = mappedKey <$> getKeysFromMappings (configKeyMappings config) key
    foundDefault =
      or [ k `isKeyPrefixOf` defaultKey
         | k <- mappedKeys
         , defaultKey <- Map.keys $ configDefaults config
         ]
  return $ foundKey || foundDefault || not (null subkeys)

-- | 'Fetch's that are safe to run without checking that there's something to
-- read because they can't contain themselves.
alwaysEnds :: Fetch a -> Bool
alwaysEnds = \case
  Pure _ -> True
  Value {} -> True
  Internal _ -> True
  Opaque _ _ -> True
  Typed _ inner -> alwaysEnds inner
  WithDefaults _ _ inner -> alwaysEnds inner
  WithEntries _ inner -> alwaysEnds inner
  FallbackDefaults _ inner -> alwaysEnds inner
  _ -> False

-- | The 'Schema' and its children, but without going inside of the ones that
-- may be infinite.
flattenSchema :: Schema -> [Schema]
flattenSchema schema
  | schemaKind schema == Group && not (schemaOptional schema) =
      concatMap flattenSchema $ schemaChildren schema
  | otherwise = [schema]

#if __GLASGOW_HASKELL__ < 808
-- | Defaults are never found in sources, but old GHCs can't tell
impossibleSource :: a
impossibleSource =
  error $ "Found a default inside of a source, which is a bug in conferer " ++
    "(please report at https://github.com/ludat/conferer/issues)"
#endif
