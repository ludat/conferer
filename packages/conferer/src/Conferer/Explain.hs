-- |
-- Copyright: (c) 2026 Lucas David Traverso
-- License: MPL-2.0
-- Maintainer: Lucas David Traverso <lucas6246@gmail.com>
-- Stability: stable
-- Portability: portable
--
-- Show the user which keys a program has and where their values come from.
--
-- The values that come from sources are never shown since they may be secrets.
{-# LANGUAGE TypeApplications #-}
module Conferer.Explain
  ( -- * Main entry point
    fetchOrExplain
  , fetchOrExplain'
    -- * Individual actions
  , explain
  , explainKey
  , check
    -- * Finding problems on the program
  , lint
  , LintProblem(..)
    -- * Keys that aren't used
  , UnusedKey(..)
  , UnusedReason(..)
  , unusedKeys
  ) where

import Control.Applicative ((<|>))
import Control.Monad (filterM)
import Data.Foldable (toList)
import Data.Function ((&))
import Data.List (find, intercalate, isPrefixOf, nub, transpose)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Typeable (Typeable)
import System.Environment (getArgs)
import System.Exit
import System.IO (hPutStr, hPutStrLn, stderr)

import Conferer.Config.Internal
import Conferer.Config.Internal.Types
import Conferer.Fetch.Internal
import Conferer.FromConfig.Internal
import Conferer.Key
import Conferer.Source.Creator (deprecatedKeys)
import Conferer.Source.Internal

-- | Same as 'Conferer.fetch' but the user can also ask about the configuration
-- using these arguments, in that case it never returns:
--
-- * @explain@ lists the keys
-- * @explain some.key@ shows the details of a key
-- * @check@ only checks if the configuration is valid
fetchOrExplain :: forall a. (FromConfig a, Typeable a, DefaultConfig a) => Config -> IO a
fetchOrExplain config = fetchOrExplain' config configDef

-- | Same as 'fetchOrExplain' but it accepts the default as a parameter
fetchOrExplain' :: forall a. (FromConfig a, Typeable a) => Config -> a -> IO a
fetchOrExplain' config configDefault = do
  args <- getArgs
  case filter (not . ("-" `isPrefixOf`)) $ takeWhile (/= "--") args of
    ["explain"] -> do
      explain config configDefault >>= putStr
      exitSuccess
    ["explain", key] ->
      explainKey config configDefault (mkKey key) >>= \case
        Right text -> putStr text >> exitSuccess
        Left text -> hPutStr stderr text >> exitFailure
    ["check"] -> do
      (problems, warnings) <- check config configDefault
      mapM_ (hPutStrLn stderr) $ problems ++ warnings
      if null problems
        then putStrLn "The configuration is valid" >> exitSuccess
        else exitFailure
    _ -> do
      result <- fetchResult "" $ addDefault "" configDefault config
      case resultValue result of
        Right value -> return value
        Left problems -> do
          mapM_ (hPutStrLn stderr . displayProblem) problems
          exitFailure

-- | Everything we know about the configuration of a program
data Program = Program
  { programSchemas :: ~[Schema]
  , programEntries :: [Entry]
  , programProblems :: [Problem]
  }

inspect :: forall a. (FromConfig a, Typeable a) => Config -> a -> IO Program
inspect config configDefault = do
  result <- fetchResult @a "" $ config & addDefault "" configDefault
  declared <- mapM (`declarationEntries` config) $ configDeclarations config
  return $ Program
    { programSchemas =
        topLevel (describeKeys "" $ fetched @a)
        ++ concatMap declarationSchemas (programDeclarations config)
    , programEntries = resultEntries result ++ concat declared
    , programProblems = either toList (const []) $ resultValue result
    }
  where
    topLevel [schema]
      | schemaKind schema == Group && schemaKey schema == "" = schemaChildren schema
    topLevel schemas = schemas

programDeclarations :: Config -> [Declaration]
programDeclarations = filter ((== Nothing) . declarationSourceIndex) . configDeclarations

-- | Keys that configure the sources, with the index of the source that uses them
sourceSchemas :: Config -> [(Int, Schema)]
sourceSchemas config =
  [ (index, schema)
  | declaration <- configDeclarations config
  , Just index <- [declarationSourceIndex declaration]
  , schema <- declarationSchemas declaration
  ]

-- | Check if the configuration is valid without using it for anything. Returns
-- errors and warnings.
check :: (FromConfig a, Typeable a) => Config -> a -> IO ([String], [String])
check config configDefault = do
  program <- inspect config configDefault
  unused <- unusedKeysIn config program
  return
    ( displayProblem <$> programProblems program
    , ("Warning: " ++) . showUnused config <$> unused
    )

-- * Listing every key

-- | List the top level keys, and where the values come from
explain :: (FromConfig a, Typeable a) => Config -> a -> IO String
explain config configDefault = do
  program <- inspect config configDefault
  unused <- unusedKeysIn config program
  let
    entries = programEntries program
    fromSources = nubKeys $ snd <$> sourceSchemas config
    section _ [] = []
    section title content = ["", title] ++ fmap ("  " ++) content
  return $ unlines $
    table (row config entries showKey <$> programSchemas program)
    ++ section "Configuration of conferer:"
        (table $ row config entries showKey <$> fromSources)
    ++ section "Not used:" (showUnused config <$> unused)
    ++ ["", "Use 'explain some.key' to get more details"]

nubKeys :: [Schema] -> [Schema]
nubKeys = go []
  where
    go _ [] = []
    go seen (schema:rest)
      | schemaKey schema `elem` seen = go seen rest
      | otherwise = schema : go (schemaKey schema : seen) rest

-- | Columns and description
row :: Config -> [Entry] -> (Key -> String) -> Schema -> ([String], Maybe Text)
row config entries showAKey schema =
  ( [ showAKey $ schemaKey schema
    , showType schema
    , summary config entries schema
    ]
  , schemaDescription schema
  )

table :: [([String], Maybe Text)] -> [String]
table [] = []
table rows =
  line ["KEY", "TYPE", "VALUE FROM"] : concatMap showRow rows
  where
    widths = fmap (maximum . fmap length) $ transpose $ ["KEY", "TYPE", ""] : fmap fst rows
    line = dropWhileEnd' . intercalate "  " . zipWith pad widths
    pad width text = text ++ replicate (width - length text) ' '
    dropWhileEnd' = reverse . dropWhile (== ' ') . reverse
    showRow (columns, description) =
      line columns : maybe [] (\text -> ["    " ++ Text.unpack text]) description

showType :: Schema -> String
showType schema =
  case schemaKind schema of
    Choice options -> intercalate " | " $ fmap Text.unpack options
    Unknown | null (words shown) || shown == "()" -> "(dynamic)"
    _ -> shown
  where
    shown =
      case show $ schemaType schema of
        "[Char]" -> "String"
        other -> other

-- | Where does a key come from, including everything inside of it
summary :: Config -> [Entry] -> Schema -> String
summary config allEntries schema =
  case schemaKind schema of
    Unknown | null entries -> "can't know, it's only used while running"
    kind | kind `elem` [Group, List] -> summarizeMany
    _ -> maybe "not set" (showOrigin config . entryOrigin) exactEntry
  where
    key = schemaKey schema
    entries = filter ((key `isKeyPrefixOf`) . entryKey) allEntries
    exactEntry = find ((== key) . entryKey) entries
    withOrigin condition = filter (condition . entryOrigin) entries
    showKeys = intercalate ", " . fmap (showKey . entryKey)
    fromUser = length $ withOrigin $ \case
      FromSource _ _ -> True
      DerivedFrom _ -> True
      _ -> False
    invalid = withOrigin $ \case { Invalid _ _ -> True; _ -> False }
    notFound = withOrigin (== Missing)
    onlyExact = all ((== key) . entryKey) $ withOrigin (`notElem` [Unset, NotApplicable])
    summarizeMany
      | not (null invalid) = "INVALID: " ++ showKeys invalid
      | not (null notFound) = "INCOMPLETE, missing: " ++ showKeys notFound
      | Just entry <- exactEntry, isSettable schema, onlyExact =
          showOrigin config $ entryOrigin entry
      | fromUser > 0 = show fromUser ++ " set by the user"
      | all ((== Unset) . entryOrigin) entries = "not set"
      | otherwise = "defaults"

-- | Explain an 'Origin' to the user, without showing values that may be secret
showOrigin :: Config -> Origin -> String
showOrigin config = \case
  FromSource index key -> showInSource config index key
  FromDefault (Just value) -> "default (" ++ Text.unpack value ++ ")"
  FromDefault Nothing -> "default"
  DerivedFrom key -> "calculated from '" ++ showKey key ++ "'"
  Unset -> "not set"
  Missing -> "MISSING"
  Invalid index key -> "INVALID: " ++ showInSource config index key
  NotApplicable -> "not used"
  ReadByOpaque -> "read by custom code"

showInSource :: Config -> Int -> Key -> String
showInSource config index = explainSettedKey (configSources config !! index)

-- * A single key

-- | Show everything about a key, or explain that it doesn't exist
explainKey ::
  (FromConfig a, Typeable a) => Config -> a -> Key -> IO (Either String String)
explainKey config configDefault key = do
  program <- inspect config configDefault
  let
    fromProgram = (,) allSources <$> findSchema key (programSchemas program)
    fromSource = listToMaybe
      [ (take index allSources, found)
      | (index, schema) <- sourceSchemas config
      , Just found <- [findSchema key [schema]]
      ]
    allSources = configSources config
  case fromProgram <|> fromSource of
    Nothing ->
      return $ Left $ unlines $
        ("The program doesn't declare the key '" ++ showKey key ++ "'")
        : [ "Did you mean '" ++ showKey other ++ "'?"
          | Just other <- [suggestion config program key]
          ]
    Just (sources, schema) -> do
      howToSet <- mapM (showHowToSet key) sources
      let
        entries = programEntries program
        current = find ((== key) . entryKey) entries
        settable = isSettable schema
      return $ Right $ unlines $
        (showKey key ++ " :: " ++ showType schema
          ++ (if schemaOptional schema then " (optional)" else ""))
        : [ "  " ++ Text.unpack text | Just text <- [schemaDescription schema] ]
        ++ [ "  Only used when '" ++ showKey other ++ "' is '" ++ Text.unpack value ++ "'"
           | Just (other, value) <- [schemaOnlyIf schema]
           ]
        ++ (if settable
              then
                [ "", "Value from: " ++ maybe "not set" (showOrigin config . entryOrigin) current
                , "", "It can be set by (the first one wins):"
                ] ++ zipWith (\n text -> "  " ++ show @Int n ++ ". " ++ text) [1..] howToSet
              else [])
        ++ showChildren entries schema
  where
    showChildren entries schema =
      case schemaKind schema of
        Group -> children $ filter ((/= schemaKey schema) . schemaKey) $ schemaChildren schema
        List -> children $ schemaChildren schema >>= \item ->
          if schemaKind item == Group then schemaChildren item else [item]
        _ -> []
        where
          children [] = []
          children schemas =
            ["", if schemaKind schema == List then "Each item has:" else "Keys:"]
            ++ fmap ("  " ++) (table $ row config entries showChild <$> schemas)
          showChild childKey =
            case (schemaKind schema, stripKeyPrefix (schemaKey schema /. "prototype") childKey) of
              (List, Just rest) ->
                intercalate "." $ filter (/= "") [showKey (schemaKey schema), "<name>", showKey rest]
              _ -> showKey childKey

-- | Sources can only explain how to set a key if it's not already there
showHowToSet :: Key -> Source -> IO String
showHowToSet key source =
  maybe (explainNotFound source key) (const $ explainSettedKey source key ++ " (already set)")
    <$> getKeyInSource source key

-- | Find the 'Schema' that explains a key
findSchema :: Key -> [Schema] -> Maybe Schema
findSchema key = listToMaybe . mapMaybe findIn
  where
    findIn schema
      | key == schemaKey schema = Just schema
      | not (schemaKey schema `isKeyPrefixOf` key) = Nothing
      | otherwise =
          case schemaKind schema of
            Group -> findSchema key $ schemaChildren schema
            Unknown -> Just schema
            List -> do
              rest <- stripKeyPrefix (schemaKey schema) key
              (item, insideItem) <- unconsKey rest
              case item of
                "keys" | insideItem == "" -> Just $ schema { schemaKind = SingleValue }
                "defaults" -> do
                  (_, insideDefault) <- unconsKey insideItem
                  inPrototype insideDefault
                _ -> inPrototype insideItem
              where
                inPrototype k =
                  findSchema (schemaKey schema /. "prototype" /. k) $ schemaChildren schema
            _ -> Nothing

-- | Can this key have a value? Groups only exist to contain other keys
isSettable :: Schema -> Bool
isSettable schema =
  case schemaKind schema of
    Group ->
      any (\child -> schemaKey child == schemaKey schema && isSettable child) $
        takeWhile ((== schemaKey schema) . schemaKey) $ schemaChildren schema
    List -> False
    _ -> True

-- * Unused keys

-- | A key that's in some source but has no effect
data UnusedKey = UnusedKey
  { unusedKey :: Key
  , unusedSourceIndex :: Int
  , unusedReason :: UnusedReason
  } deriving (Show, Eq)

-- | Why a key has no effect
data UnusedReason
  = NotDeclared (Maybe Key)
  -- ^ Nobody declared it, may have a suggestion of the correct one
  | TooLate
  -- ^ It configures a source that was created before reading this one
  deriving (Show, Eq)

-- | Get the keys that are present in the sources but nobody uses.
--
-- It can't know about the keys that are read using functions like
-- 'Conferer.fetchKey', so this doesn't mean that there is a problem.
unusedKeys :: (FromConfig a, Typeable a) => Config -> a -> IO [UnusedKey]
unusedKeys config configDefault =
  inspect config configDefault >>= unusedKeysIn config

unusedKeysIn :: Config -> Program -> IO [UnusedKey]
unusedKeysIn config program =
  concat <$> mapM unusedInSource (zip [0..] $ configSources config)
  where
    unusedInSource (index, source) = do
      keys <- getSubkeysInSource source ""
      -- Some sources list keys that only contain others
      present <- filterM (fmap isJust . getKeyInSource source) $ nub keys
      return $ mapMaybe (\key -> UnusedKey key index <$> reason index key) present

    isKnownIn schemas key = maybe False isSettable $ findSchema key schemas

    reason index key
      | isKnownIn (programSchemas program) key = Nothing
      | null usedBy = Just $ NotDeclared $ suggestion config program key
      | any (> index) usedBy = Nothing
      | otherwise = Just TooLate
      where
        usedBy =
          [ sourceIndex
          | (sourceIndex, schema) <- sourceSchemas config
          , any (isKnownIn [schema]) $ key : renamed
          ]
        renamed =
          [ newKey /. rest
          | (newKey, oldKey) <- deprecatedKeys
          , Just rest <- [stripKeyPrefix oldKey key]
          ]

showUnused :: Config -> UnusedKey -> String
showUnused config UnusedKey {..} =
  showInSource config unusedSourceIndex unusedKey ++
    case unusedReason of
      NotDeclared Nothing -> ": the program doesn't declare this key"
      NotDeclared (Just other) ->
        ": the program doesn't declare this key, did you mean '" ++ showKey other ++ "'?"
      TooLate -> ": it has no effect here, it's needed before reading this source"

-- | Find a key that only differs on how the words are separated, since it's
-- easy to confuse @server.port@ and @serverPort@ (specially on env vars)
suggestion :: Config -> Program -> Key -> Maybe Key
suggestion config program key =
  find (\other -> other /= key && squash other == squash key) $
    fmap schemaKey $ filter isSettable $
    concatMap (nestedSchemas 4) $
    programSchemas program ++ fmap snd (sourceSchemas config)
  where squash = Text.concat . rawKeyComponents

-- | A schema and its children up to some depth (since they may be infinite)
nestedSchemas :: Int -> Schema -> [Schema]
nestedSchemas depth schema
  | depth <= 0 = [schema]
  | otherwise = schema : concatMap (nestedSchemas $ depth - 1) (schemaChildren schema)

-- * Lint

-- | Problems on the program itself
data LintProblem
  = Undocumented Key
  | Duplicated Key
  deriving (Show, Eq)

-- | Find problems on the description of a type, intended for tests:
--
-- > lint (describeKeys "" (fetched @AppConfig)) `shouldBe` []
lint :: [Schema] -> [LintProblem]
lint schemas =
  fmap Undocumented (nub $ concatMap (undocumented 4) schemas)
  ++ fmap Duplicated (nub $ duplicated $ concatMap (nestedSchemas 4) schemas)
  where
    undocumented :: Int -> Schema -> [Key]
    undocumented depth schema =
      [ schemaKey schema | not (isContainer schema), schemaDescription schema == Nothing ]
      ++ (if depth <= 0 then [] else concatMap (undocumented $ depth - 1) children)
      where
        -- These have the description on the parent
        children = filter (not . isPartOfParent) $ schemaChildren schema
        isPartOfParent child =
          not (isContainer child)
          && schemaKey child `elem` [schemaKey schema, schemaKey schema /. "prototype"]
    isContainer schema = schemaKind schema `elem` [Group, List]

    duplicated allSchemas = go $ filter (not . isContainer) allSchemas
    go [] = []
    go (schema:rest) =
      [ schemaKey schema | any (collides schema) rest ] ++ go rest
    collides a b =
      schemaKey a == schemaKey b
      && fromMaybe True ((==) <$> schemaOnlyIf a <*> schemaOnlyIf b)
