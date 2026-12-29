-- |
-- Copyright: (c) 2019 Lucas David Traverso
-- License: MPL-2.0
-- Maintainer: Lucas David Traverso <lucas6246@gmail.com>
-- Stability: stable
-- Portability: portable
--
-- FromConfig instance for hspec
{-# OPTIONS_GHC -fno-warn-orphans #-}
{-# OPTIONS_GHC -Wno-deprecations #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE ApplicativeDo #-}
module Conferer.FromConfig.Hspec where

import Conferer.FromConfig

import Data.Text (toLower)
import Data.Dynamic (toDyn, Dynamic)

import qualified Test.Hspec.Core.Runner as Hspec
#if MIN_VERSION_hspec_core(2,8,0)
import qualified Test.Hspec.Core.Format as Hspec
#if MIN_VERSION_hspec_core(2,11,0)
import qualified Test.Hspec.Api.Formatters.V1 as FormattersV1
#else
import qualified Test.Hspec.Core.Formatters.V1 as FormattersV1
#endif
import qualified Test.Hspec.Core.Formatters.V2 as FormattersV2
#else
import qualified Test.Hspec.Core.Formatters as FormattersV1
#endif


#if MIN_VERSION_hspec_core(2,9,0)
instance FromConfig Hspec.UnicodeMode where
  fromConfig =
    fetchFromConfigWith (
      (\case
        "auto" -> Just Hspec.UnicodeAuto
        "never" -> Just Hspec.UnicodeNever
        "always" -> Just Hspec.UnicodeAlways
        _ -> Nothing
      ) . toLower)

newtype AvailableFormatters =
  AvailableFormatters [(String, Hspec.FormatConfig -> IO Hspec.Format)]
#endif

#if MIN_VERSION_hspec_core(2,8,0)
newtype Format
  = Format { unFormat :: Hspec.FormatConfig -> IO Hspec.Format }

instance FromConfig Format where
  fromConfig =
    fmap (Format . FormattersV2.formatterToFormat) $ fetchFromConfigWith (
      (\case
        "silent" -> Just FormattersV2.silent
        "checks" -> Just FormattersV2.checks
        "specdoc" -> Just FormattersV2.specdoc
        "progress" -> Just FormattersV2.progress
        "failed-examples" -> Just FormattersV2.failed_examples
        "failed_examples" -> Just FormattersV2.failed_examples
        _ -> Nothing
      ) . toLower)
#endif

instance FromConfig Hspec.ColorMode where
  fromConfig =
    fetchFromConfigWith $
    (\case
      "auto" -> Just Hspec.ColorAuto
      "never" -> Just Hspec.ColorNever
      "always" -> Just Hspec.ColorAlways
      _ -> Nothing
    ) . toLower

instance FromConfig FormattersV1.Formatter where
  fromConfig =
    fetchFromConfigWith $
    (\case
      "silent" -> Just FormattersV1.silent
#if MIN_VERSION_hspec_core(2,7,10)
      "checks" -> Just FormattersV1.checks
#endif
      "specdoc" -> Just FormattersV1.specdoc
      "progress" -> Just FormattersV1.progress
      "failed-examples" -> Just FormattersV1.failed_examples
      "failed_examples" -> Just FormattersV1.failed_examples
      _ -> Nothing
    ) . toLower

instance DefaultConfig Hspec.Config where
  configDef = Hspec.defaultConfig

-- | Deconstruct a 'Hspec.Config' into a many key/dynamic pairs to
-- provide valid defaults for downstream 'fetchFromConfig'
desconstructHspecConfigToDefaults :: Hspec.Config -> [(Key, Dynamic)]
desconstructHspecConfigToDefaults Hspec.Config{..} =
  [ ("dryRun", toDyn configDryRun)
#if MIN_VERSION_hspec_core(2,9,0)
  , ("failFast", toDyn configFailFast)
#else
  , ("fastFail", toDyn configFastFail)
#endif
  , ("rerun", toDyn configRerun)
  , ("quickCheckMaxSuccess", toDyn configQuickCheckMaxSuccess)
  , ("quickCheckMaxDiscardRatio", toDyn configQuickCheckMaxDiscardRatio)
  , ("quickCheckMaxSize", toDyn configQuickCheckMaxSize)
  , ("smallCheckDepth", toDyn configSmallCheckDepth)
  , ("colorMode", toDyn configColorMode)
  , ("htmlOutput", toDyn configHtmlOutput)
#if !MIN_VERSION_hspec_core(2,11,0)
  , ("formatter", toDyn configFormatter)
#endif
  , ("rerunAllOnSuccess", toDyn configRerunAllOnSuccess)
  , ("filterPredicate", toDyn configFilterPredicate)
#if !MIN_VERSION_hspec_core(2,8,0)
  , ("outputFile", toDyn configOutputFile)
#endif
#if MIN_VERSION_hspec_core(2,1,1)
  , ("skipPredicate", toDyn configSkipPredicate)
#endif
#if MIN_VERSION_hspec_core(2,1,9)
  , ("concurrentJobs", toDyn configConcurrentJobs)
#endif
#if MIN_VERSION_hspec_core(2,4,0)
  , ("ignoreConfigFile", toDyn configIgnoreConfigFile)
  , ("printCpuTime", toDyn configPrintCpuTime)
  , ("diff", toDyn configDiff)
#endif
#if MIN_VERSION_hspec_core(2,4,2)
  , ("failureReport", toDyn configFailureReport)
#endif
#if MIN_VERSION_hspec_core(2,7,0)
  , ("focusedOnly", toDyn configFocusedOnly)
  , ("failOnFocused", toDyn configFailOnFocused)
#endif
#if MIN_VERSION_hspec_core(2,7,3)
  , ("randomize", toDyn configRandomize)
#endif
#if MIN_VERSION_hspec_core(2,8,0)
  , ("printSlowItems", toDyn configPrintSlowItems)
  , ("quickCheckMaxShrinks", toDyn configQuickCheckMaxShrinks)
  , ("times", toDyn configTimes)
  , ("format", toDyn $ Format <$> configFormat)
#endif
#if MIN_VERSION_hspec_core(2,9,0)
  , ("unicodeMode", toDyn configUnicodeMode)
  , ("availableFormatters", toDyn $ NotUserConfigurable configAvailableFormatters)
#endif
#if MIN_VERSION_hspec_core(2,9,2)
  , ("prettyPrint", toDyn configPrettyPrint)
#endif
#if MIN_VERSION_hspec_core(2,10,0)
  , ("prettyPrintFunction", toDyn configPrettyPrintFunction)
#endif
#if MIN_VERSION_hspec_core(2,10,2)
  , ("failOnPending", toDyn configFailOnPending)
#endif
#if MIN_VERSION_hspec_core(2,10,5)
  , ("failOnEmpty", toDyn configFailOnEmpty)
#endif
#if MIN_VERSION_hspec_core(2,10,6)
  , ("diffContext", toDyn configDiffContext)
  , ("externalDiff", toDyn configExternalDiff)
#endif
#if MIN_VERSION_hspec_core(2,11,0)
  , ("failOnEmptyDescription", toDyn configFailOnEmptyDescription)
#endif
#if MIN_VERSION_hspec_core(2,11,2)
  , ("expertMode", toDyn configExpertMode)
#endif
#if MIN_VERSION_hspec_core(2,11,5)
  , ("formatException", toDyn configFormatException)
#endif
#if MIN_VERSION_hspec_core(2,11,8)
  , ("seed", toDyn configSeed)
#else
  , ("quickCheckSeed", toDyn configQuickCheckSeed)
#endif
#if MIN_VERSION_hspec_core(2,11,10)
  , ("annotations", toDyn $ NotUserConfigurable configAnnotations)
#endif
  ]

instance FromConfig Hspec.Config where
  fromConfig = withDefaults desconstructHspecConfigToDefaults $ do
    configDryRun <- field "dryRun" "Report the tests without running them"
#if MIN_VERSION_hspec_core(2,9,0)
    configFailFast <- field "failFast" "Stop on the first failure"
#else
    configFastFail <- field "fastFail" "Stop on the first failure"
#endif
    configRerun <- field "rerun" "Only run the tests that failed on the previous run"
    configQuickCheckMaxSuccess <- field "quickCheckMaxSuccess" "Successful tests needed for a QuickCheck property to pass"
    configQuickCheckMaxDiscardRatio <- field "quickCheckMaxDiscardRatio" "Maximum of discarded tests by successful one for QuickCheck"
    configQuickCheckMaxSize <- field "quickCheckMaxSize" "Size to use for the biggest QuickCheck test cases"
    configSmallCheckDepth <- field "smallCheckDepth" "Maximum depth for SmallCheck"
    configColorMode <- field "colorMode" "Use colors: auto, never or always"
    configHtmlOutput <- field "htmlOutput" "Produce html"
    configFormatter <- field "formatter" "Formatter for the results: silent, checks, specdoc, progress or failed-examples"
    configRerunAllOnSuccess <- field "rerunAllOnSuccess" "Run every test after a successful rerun"
    configFilterPredicate <- internalField "filterPredicate"
#if !MIN_VERSION_hspec_core(2,8,0)
    configOutputFile <- internalField "outputFile"
#endif
#if MIN_VERSION_hspec_core(2,1,1)
    configSkipPredicate <- internalField "skipPredicate"
#endif
#if MIN_VERSION_hspec_core(2,1,9)
    configConcurrentJobs <- field "concurrentJobs" "Maximum number of tests to run in parallel"
#endif
#if MIN_VERSION_hspec_core(2,4,0)
    configIgnoreConfigFile <- field "ignoreConfigFile" "Ignore .hspec config files"
    configPrintCpuTime <- field "printCpuTime" "Include the cpu time on the summary"
    configDiff <- field "diff" "Show colorized diffs"
#endif
#if MIN_VERSION_hspec_core(2,4,2)
    configFailureReport <- field "failureReport" "File used to read and write the failures for rerun"
#endif
#if MIN_VERSION_hspec_core(2,7,0)
    configFocusedOnly <- field "focusedOnly" "Only run the focused tests"
    configFailOnFocused <- field "failOnFocused" "Fail if there are focused tests"
#endif
#if MIN_VERSION_hspec_core(2,7,3)
    configRandomize <- field "randomize" "Run the tests in random order"
#endif
#if MIN_VERSION_hspec_core(2,8,0)
    configPrintSlowItems <- field "printSlowItems" "How many of the slowest tests to print"
    configQuickCheckMaxShrinks <- field "quickCheckMaxShrinks" "Maximum number of shrinks for QuickCheck, 0 to disable them"
    configTimes <- field "times" "Print how long each test takes"
    configFormat <- fmap unFormat <$> field "format" "Format of the results: silent, checks, specdoc, progress or failed-examples"
#endif
#if MIN_VERSION_hspec_core(2,9,0)
    configUnicodeMode <- field "unicodeMode" "Use unicode: auto, never or always"
    configAvailableFormatters <- internalField "availableFormatters"
#endif
#if MIN_VERSION_hspec_core(2,9,2)
    configPrettyPrint <- field "prettyPrint" "Pretty print the values when there is a failure"
#endif
#if MIN_VERSION_hspec_core(2,10,0)
    configPrettyPrintFunction <- internalField "prettyPrintFunction"
#endif
#if MIN_VERSION_hspec_core(2,10,2)
    configFailOnPending <- field "failOnPending" "Fail if there are pending tests"
#endif
#if MIN_VERSION_hspec_core(2,10,5)
    configFailOnEmpty <- field "failOnEmpty" "Fail if no test was run"
#endif
#if MIN_VERSION_hspec_core(2,10,6)
    configDiffContext <- field "diffContext" "Lines of context to show on diffs"
    configExternalDiff <- internalField "externalDiff"
#endif
#if MIN_VERSION_hspec_core(2,11,0)
    configFailOnEmptyDescription <- field "failOnEmptyDescription" "Fail if there are tests without a description"
#endif
#if MIN_VERSION_hspec_core(2,11,2)
    configExpertMode <- field "expertMode" "Print less information, for people that already know hspec"
#endif
#if MIN_VERSION_hspec_core(2,11,5)
    configFormatException <- internalField "formatException"
#endif
#if MIN_VERSION_hspec_core(2,11,8)
    configSeed <- field "seed" "Seed for everything that is random"
#else
    configQuickCheckSeed <- field "quickCheckSeed" "Seed for QuickCheck"
#endif
#if MIN_VERSION_hspec_core(2,11,10)
    configAnnotations <- internalField "annotations"
#endif
    pure Hspec.Config
      {
#if MIN_VERSION_hspec_core(2,11,8)
        configQuickCheckSeed = Nothing
      ,
#endif
        ..
      }
