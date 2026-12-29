-- |
-- Copyright: (c) 2019 Lucas David Traverso
-- License: MPL-2.0
-- Maintainer: Lucas David Traverso <lucas6246@gmail.com>
-- Stability: stable
-- Portability: portable
--
-- Public API module providing some helper functions related to files
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
module Conferer.Source.Files where

import Control.Exception
import Control.Monad (forM_, unless, when)
import Data.List (intercalate, nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import Data.Typeable (Typeable)
import System.Directory (doesFileExist, makeAbsolute)
import System.FilePath
import System.IO (hPutStrLn, stderr)

import Conferer.Config
import Conferer.Fetch.Internal (isFromSource, throwProblem)
import Conferer.FromConfig

-- | Key with the name of the environment, used to choose the default file
environmentKey :: Key
environmentKey = "conferer.env"

-- | Key with the path of the config file that 'Conferer.mkConfig' uses
configFileKey :: Key
configFileKey = "conferer.config.file"

-- | Names that these keys had before everything that configures conferer moved
-- inside of @conferer@. They still work but print a warning.
deprecatedKeys :: [(Key, Key)]
deprecatedKeys =
  [ (environmentKey, "env")
  , (configFileKey, "config.file")
  ]

-- | Exception for when the user asks for a file that's not there
data RequestedFileNotFound =
  RequestedFileNotFound FilePath [Key]
  deriving (Eq)

instance Show RequestedFileNotFound where
  show (RequestedFileNotFound path keys) =
    concat
    [ "The config file '"
    , path
    , "' doesn't exist, it was requested using: "
    , intercalate ", " $ fmap showKey keys
    ]

instance Exception RequestedFileNotFound

-- | Helper function to get a file from the config specifying the extension and using
-- current env
--
-- If the user explicitly asks for a file it must exist, but the default one
-- (@config\/{env}.{extension}@) may not.
getFilePathFromEnv :: Key -> String -> Config -> IO FilePath
getFilePathFromEnv key extension originalConfig = do
  let config = originalConfig & addKeyMappings deprecatedKeys
  (env, _) <- fetchWarning @(Maybe String) environmentKey config
  let defaultPath = "config" </> fromMaybe "development" env <.> extension
  (File path, userKeys) <- fetchWarning @File key $ config & addDefault key (File defaultPath)
  unless (null userKeys) $ do
    fileExists <- doesFileExist path
    unless fileExists $ do
      absolutePath <- makeAbsolute path
      throwIO $ RequestedFileNotFound absolutePath userKeys
  return path
  where
    -- Also returns the keys that were set by the user
    fetchWarning :: forall a. (FromConfig a, Typeable a) => Key -> Config -> IO (a, [Key])
    fetchWarning aKey config = do
      result <- fetchResult aKey config
      let
        userKeys =
          nub [ foundKey
              | entry <- resultEntries result
              , isFromSource entry
              , FromSource _ foundKey <- [entryOrigin entry]
              ]
      forM_ deprecatedKeys $ \(newKey, oldKey) ->
        when (newKey `isKeyPrefixOf` aKey && any (oldKey `isKeyPrefixOf`) userKeys) $
          hPutStrLn stderr $
            "Warning: the key '" ++ showKey oldKey ++
            "' is deprecated, use '" ++ showKey newKey ++ "' instead"
      case resultValue result of
        Right a -> return (a, userKeys)
        Left (problem :| _) -> throwProblem problem

-- | Show a key the way users write it
showKey :: Key -> String
showKey = Text.unpack . Text.intercalate "." . rawKeyComponents
