-- |
-- Copyright: (c) 2019 Lucas David Traverso
-- License: MPL-2.0
-- Maintainer: Lucas David Traverso <lucas6246@gmail.com>
-- Stability: stable
-- Portability: portable
--
-- Public API module providing some helper functions related to files
{-# LANGUAGE TypeApplications #-}
module Conferer.Source.Files
  ( fileFromEnv
  , environmentKey
  , configFileKey
  , RequestedFileNotFound(..)
  ) where

import Control.Exception
import Control.Monad (unless)
import Data.Dynamic (toDyn)
import Data.List (intercalate, nub)
import System.Directory (doesFileExist, makeAbsolute)
import System.FilePath

import Conferer.Config
import Conferer.Fetch.Internal
import Conferer.FromConfig
import Conferer.Source.Creator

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

-- | Get the path of a config file from some key, by default it's
-- @config\/{env}.{extension}@.
--
-- If the user explicitly asks for a file it must exist, but the default one
-- may not.
fileFromEnv :: Key -> String -> Fetch (IO FilePath)
fileFromEnv key extension =
  Deriving environmentKey environment defaultFile $
    WithEntries checkRequested $
      field @File key "Path of the config file"
  where
    environment =
      Just <$>
        fieldWithDefault @String environmentKey
          "Name of the environment, used to choose the default config file" "development"
    defaultFile env =
      [(key, toDyn $ File $ "config" </> env <.> extension)]

    checkRequested :: [Entry] -> File -> IO FilePath
    checkRequested entries (File path) = do
      let userKeys = nub $ entryKey <$> filter isFromSource entries
      unless (null userKeys) $ do
        fileExists <- doesFileExist path
        unless fileExists $ do
          absolutePath <- makeAbsolute path
          throwIO $ RequestedFileNotFound absolutePath userKeys
      return path
