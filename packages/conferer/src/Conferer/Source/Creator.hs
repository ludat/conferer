-- |
-- Copyright: (c) 2026 Lucas David Traverso
-- License: MPL-2.0
-- Maintainer: Lucas David Traverso <lucas6246@gmail.com>
-- Stability: unstable
-- Portability: portable
--
-- Creating 'Source's and adding them to a 'Config'
module Conferer.Source.Creator where

import Control.Monad (foldM, forM_, when)
import Data.Function ((&))
import Data.List.NonEmpty (NonEmpty (..))
import System.IO (hPutStrLn, stderr)

import Conferer.Config.Internal
import Conferer.Config.Internal.Types
import Conferer.Fetch.Internal
import Conferer.Key
import Conferer.Source.Internal

-- | The type for creating a 'Source'. Some sources require a certain
-- configuration to be initialized (for example: the redis source needs
-- connection info to connect to the server), that configuration comes from the
-- sources that were added before.
--
-- If it doesn't need any configuration use 'pure'
type SourceCreator = Fetch (IO Source)

-- | Create a 'Source' using arbitrary code. Prefer 'pure' or any other way of
-- creating a 'Fetch', since conferer can't know which keys this uses.
opaqueSource :: (Config -> IO Source) -> SourceCreator
opaqueSource create = pure <$> opaque (\_key config -> create config)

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

-- | Instantiate a 'Source' using a 'SourceCreator' and add it to the 'Config'
addSource :: SourceCreator -> Config -> IO Config
addSource creator config = do
  let readKeys = runFetch "" $ config & addKeyMappings deprecatedKeys
  result <- readKeys creator
  forM_ (resultEntries result) warnDeprecated
  createSource <- case resultValue result of
    Right create -> return create
    Left (problem :| _) -> throwProblem problem
  newSource <- createSource
  let
    declaration = Declaration
      { declarationSchemas = describeKeys "" creator
      , declarationEntries = const $ return $ resultEntries result
      , declarationSourceIndex = Just $ length $ configSources config
      }
  return $
    config
    { configSources = configSources config ++ [ newSource ]
    , configDeclarations = configDeclarations config ++ [ declaration ]
    }
  where
    warnDeprecated entry =
      forM_ deprecatedKeys $ \(newKey, oldKey) ->
        case entryOrigin entry of
          FromSource _ foundKey ->
            when (newKey `isKeyPrefixOf` entryKey entry && oldKey `isKeyPrefixOf` foundKey) $
              hPutStrLn stderr $
                "Warning: the key '" ++ showKey oldKey ++
                "' is deprecated, use '" ++ showKey newKey ++ "' instead"
          _ -> return ()

-- | Instantiate several 'Source's and add them to the config in the order
-- defined by the list
addSources :: [SourceCreator] -> Config -> IO Config
addSources sources config = foldM (flip addSource) config sources
