{-# LANGUAGE CPP #-}
module Main where

import System.FilePath ((</>))
import Test.Tasty      (TestTree)

import qualified Dhall.Test.Bounded
import qualified Dhall.Test.CacheFill
import qualified Dhall.Test.DelayedNormalization
import qualified Dhall.Test.NormalForm
import qualified Dhall.Test.Dhall
import qualified Dhall.Test.Diff
import qualified Dhall.Test.DirectoryTree
import qualified Dhall.Test.CSE
import qualified Dhall.Test.Format
import qualified Dhall.Test.Freeze
import qualified Dhall.Test.Import
import qualified Dhall.Test.Lint
import qualified Dhall.Test.Normalization
import qualified Dhall.Test.Package
import qualified Dhall.Test.Parser
import qualified Dhall.Test.QuickCheck
import qualified Dhall.Test.Regression
import qualified Dhall.Test.Repl
import qualified Dhall.Test.Schemas
import qualified Dhall.Test.SemanticHash
import qualified Dhall.Test.SemisemanticCache
import qualified Dhall.Test.Substitution
#ifndef CROSS
import qualified Dhall.Test.TH
#endif
import qualified Dhall.Test.Tags
import qualified Dhall.Test.Tutorial
import qualified Dhall.Test.TypeInference
import qualified Dhall.Test.TypingContext
import qualified Dhall.Test.Server
import qualified GHC.IO.Encoding
import qualified System.Directory
import qualified System.Environment
import qualified System.IO
import qualified Test.Tasty

getAllTests :: IO TestTree
getAllTests = do
    normalizationTests <- Dhall.Test.Normalization.getTests

    parsingTests <- Dhall.Test.Parser.getTests

    formattingTests <- Dhall.Test.Format.getTests

    typeinferenceTests <- Dhall.Test.TypeInference.getTests

    importingTests <- Dhall.Test.Import.getTests

    cacheFillTests <- Dhall.Test.CacheFill.getTests

    delayedNormalizationTests <- Dhall.Test.DelayedNormalization.getTests

    normalFormTests <- Dhall.Test.NormalForm.getTests

    semisemanticCacheTests <- Dhall.Test.SemisemanticCache.getTests

    lintTests <- Dhall.Test.Lint.getTests

    cseTests <- Dhall.Test.CSE.getTests

    tagsTests <- Dhall.Test.Tags.getTests

    diffTests <- Dhall.Test.Diff.getTests

    semanticHashTests <- Dhall.Test.SemanticHash.getTests

    freezeTests <- Dhall.Test.Freeze.getTests

    schemaTests <- Dhall.Test.Schemas.getTests

    let testTree =
            Test.Tasty.testGroup "Dhall Tests"
                [ normalizationTests
                , parsingTests
                , importingTests
                , cacheFillTests
                , delayedNormalizationTests
                , normalFormTests
                , semisemanticCacheTests
                , typeinferenceTests
                , formattingTests
                , lintTests
                , cseTests
                , diffTests
                , semanticHashTests
                , tagsTests
                , freezeTests
                , schemaTests
                , Dhall.Test.DirectoryTree.tests
                , Dhall.Test.Regression.tests
                , Dhall.Test.Repl.tests
                , Dhall.Test.Substitution.tests
                , Dhall.Test.TypingContext.tests
                , Dhall.Test.Tutorial.tests
                , Dhall.Test.QuickCheck.tests
                , Dhall.Test.Dhall.tests
                , Dhall.Test.Bounded.tests
#ifndef CROSS
                , Dhall.Test.TH.tests
#endif
                , Dhall.Test.Package.tests
                ]

    return testTree

main :: IO ()
main = do
    GHC.IO.Encoding.setLocaleEncoding System.IO.utf8

    -- CLI and REPL tests re-execute this program to own the standard handles.
    -- Return before the import test server starts.
    isReplWorker <- Dhall.Test.Repl.runAsReplWorker
    if isReplWorker
        then return ()
        else do
            isCliWorker <- Dhall.Test.Bounded.runAsCliWorker
            if isCliWorker then return () else runTests

runTests :: IO ()
runTests = do
    pwd <- System.Directory.getCurrentDirectory

    System.Environment.setEnv "XDG_CACHE_HOME" (pwd </> ".cache")

    System.Environment.setEnv "DHALL_TEST_VAR" "6 * 7"

    -- Make test failures easier to find by eliding the successes.
    -- https://github.com/feuerbach/tasty/issues/273#issuecomment-657054281
    System.Environment.setEnv "TASTY_HIDE_SUCCESSES" "true"

    -- Import tests share process-wide DHALL_HEADERS. tasty-1.5.4's default -j
    -- is getNumProcessors (and it raises +RTS -N), so RTS -N1 is not enough.
    System.Environment.setEnv "TASTY_NUM_THREADS" "1"

    Dhall.Test.Server.withServers $ do
        allTests <- getAllTests

        Test.Tasty.defaultMain allTests
