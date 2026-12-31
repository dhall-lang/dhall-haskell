{-# LANGUAGE OverloadedStrings #-}

module Dhall.Test.Bounded (tests, runAsCliWorker) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (evaluate, try)
import Control.Monad (void)
import Data.Foldable (for_)
import Data.List (isInfixOf)
import Data.Void (Void)
import Dhall.Bounded (Bound (..))
import GHC.Clock (getMonotonicTime)
import Dhall.Main (Options (..), command, parserInfoOptions)
import qualified Control.Monad.Trans.State.Strict
import qualified Dhall.Context
import qualified Dhall.Import
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, renderFailure)
import System.Environment (getArgs, getExecutablePath, withArgs)
import System.Exit (ExitCode (..))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import qualified Dhall.Bounded as Bounded
import qualified Dhall.Core as Core
import qualified Dhall.Eval as Eval
import qualified Dhall.Main as Main
import qualified Dhall.Parser as Parser
import qualified Dhall.Pretty as Pretty
import qualified Prettyprinter as Prettyprinter
import qualified System.Directory as Directory
import qualified Test.Tasty

tests :: TestTree
tests =
    Test.Tasty.testGroup "bounded output"
        [ limitsAreIndependentFlags
        , truncatedRenderingEndsWithEllipsis
        , allocationLimitStopsNormalization
        , outputBudgetStopsQuoting
        , compositionalTypeHonorsOutputBudget
        , timeLimitInterruptsPureWork
        , utf8BudgetCountsBytes
        , truncatedMarkerFitsInBudget
        , exactFitNewlineIsComplete
        , quoteCutoffIsNotPrintedSyntax
        , bytesQuoteBudget
        , primitiveQuoteBudgets
        , quoteCutoffHonorsBudget
        , cancelledLimitCleansUp
        , cliOutputFileUnchangedOnRefusal
        , cliAllocationAndTimeLimits
        , cliUncappedRenderHonorsAllocation
        , cliAllocationCoversTypecheck
        , cliResolveDecodeLimits
        , cliQuoteCutoffStdout
        ]

limitsAreIndependentFlags :: TestTree
limitsAreIndependentFlags = testCase "output, allocation, and time are separate flags" $ do
    case execParserPure defaultPrefs parserInfoOptions [] of
        Success opts -> do
            maxOutputSize opts @?= Nothing
            maxAllocation opts @?= Nothing
            maxEvaluationTime opts @?= Nothing
        other -> assertFailure ("expected success, got " <> showResult other)

    case execParserPure defaultPrefs parserInfoOptions ["--max-output-size=1100"] of
        Success opts -> do
            maxOutputSize opts @?= Just 1100
            maxAllocation opts @?= Nothing
            maxEvaluationTime opts @?= Nothing
        other -> assertFailure ("expected success, got " <> showResult other)

    case execParserPure defaultPrefs parserInfoOptions
            ["--max-output-size=1100", "--max-allocation=1048576", "--max-evaluation-time=30"] of
        Success opts -> do
            maxOutputSize opts @?= Just 1100
            maxAllocation opts @?= Just 1048576
            maxEvaluationTime opts @?= Just 30
        other -> assertFailure ("expected success, got " <> showResult other)

    case execParserPure defaultPrefs parserInfoOptions ["--cse"] of
        Success opts ->
            cse opts @?= Just Core.defaultCSEOptions
        other ->
            assertFailure ("--cse failed: " <> showResult other)

    case execParserPure defaultPrefs parserInfoOptions ["--cse", "--cse-min-size=100"] of
        Success opts ->
            cse opts @?= Just Core.defaultCSEOptions { Core.cseMinNodes = 100 }
        other ->
            assertFailure ("--cse-min-size failed: " <> showResult other)

    for_ ["--max-output-size", "--max-allocation", "--max-evaluation-time"] $ \flag ->
        case execParserPure defaultPrefs parserInfoOptions [flag] of
            Failure _ -> return ()
            other -> assertFailure (flag <> " without a value should fail, got " <> showResult other)

    case execParserPure defaultPrefs parserInfoOptions ["--help"] of
        Failure failure -> do
            let (msg, _) = renderFailure failure "dhall"
            assertBool "usage should name the output argument" ("--max-output-size BYTES" `isInfix` msg)
            assertBool "usage should name the allocation argument" ("--max-allocation BYTES" `isInfix` msg)
            assertBool "usage should name the time argument" ("--max-evaluation-time SECONDS" `isInfix` msg)
            assertBool "usage should not offer a bare output flag" (not ("[--max-output-size BYTES | --max-output-size]" `isInfix` msg))
        other ->
            assertFailure ("expected help failure, got " <> showResult other)
  where
    isInfix needle haystack = Text.isInfixOf (Text.pack needle) (Text.pack haystack)

    showResult Success{} = "Success"
    showResult Failure{} = "Failure"
    showResult CompletionInvoked{} = "CompletionInvoked"

allocationLimitStopsNormalization :: TestTree
allocationLimitStopsNormalization = testCase "allocation cap applies with or without an output budget" $ do
    expr <- case Parser.exprFromText mempty source of
        Left err -> assertFailure (show err)
        Right parsed -> return (Core.denote parsed :: Core.Expr Void Core.Import)
    over <- Bounded.normalizeLimited (Just 1) Nothing Nothing expr
        :: IO (Either Bounded.WorkLimit (Eval.Quoted (Core.Expr Void Core.Import)))
    case over of
        Left Bounded.AllocationExceeded -> return ()
        Left other -> assertFailure (show other)
        Right _ -> assertFailure "normalization finished within the allocation cap"
    combined <- Bounded.normalizeLimited (Just 1) Nothing (Just 1000000) expr
        :: IO (Either Bounded.WorkLimit (Eval.Quoted (Core.Expr Void Core.Import)))
    case combined of
        Left Bounded.AllocationExceeded -> return ()
        Left other -> assertFailure (show other)
        Right _ -> assertFailure "output budget disabled the allocation cap"
  where
    source =
        "Natural/fold 4000 (List Natural) (\\(x : Natural) -> \\(xs : List Natural) -> [x] # xs) ([] : List Natural)"

timeLimitInterruptsPureWork :: TestTree
timeLimitInterruptsPureWork = testCase "time limit interrupts pure work" $ do
    start <- getMonotonicTime
    result <- Bounded.runLimited Nothing (Just 100000) (evaluate (burn 80000000))
    elapsed <- fmap (subtract start) getMonotonicTime
    case result of
        Left Bounded.TimeExceeded ->
            assertBool
                ("time limit returned too late: " <> show elapsed)
                (elapsed < 2)
        Left other ->
            assertFailure (show other <> " after " <> show elapsed)
        Right _ ->
            assertFailure ("pure work finished inside the time limit after " <> show elapsed)
  where
    -- 'show' allocates, so the loop hits the heap checks where the watcher
    -- can interrupt it.  A tight unboxed loop would not.
    burn :: Int -> Int
    burn n = go n 0
      where
        go 0 acc = acc
        go i acc = go (i - 1) (acc + length (show i))

outputBudgetStopsQuoting :: TestTree
outputBudgetStopsQuoting = testCase "output bytes stop quoting a large record early" $ do
    let fields =
            Text.intercalate ", "
                [ "f" <> Text.pack (show i) <> " = " <> Text.pack (show i) | i <- [1 .. 80 :: Int] ]
        source = "{ " <> fields <> " }"
    expr <- case Parser.exprFromText mempty source of
        Left err -> assertFailure (show err)
        Right parsed -> return (Core.denote parsed :: Core.Expr Void Core.Import)
    quoted <- Bounded.normalizeLimited Nothing Nothing (Just 80) expr
        :: IO (Either Bounded.WorkLimit (Eval.Quoted (Core.Expr Parser.Src Core.Import)))
    case quoted of
        Left reason -> assertFailure (show reason)
        Right (Eval.QuotedComplete _) -> assertFailure "expected quoting to stop"
        Right Eval.QuotedCut -> return ()

-- | Compositional type-checking used to quote the full inferred type even
--   when @--max-output-size@ was set.  A large record type should still stop
--   quoting on that fast path.
compositionalTypeHonorsOutputBudget :: TestTree
compositionalTypeHonorsOutputBudget =
    testCase "compositional type path honors --max-output-size" $ do
        let fields =
                Text.intercalate ", "
                    [ "f" <> Text.pack (show i) <> " = " <> Text.pack (show i)
                    | i <- [1 .. 80 :: Int]
                    ]
            source = "{ " <> fields <> " }"
        parsed <- case Parser.exprFromText mempty source of
            Left err -> assertFailure (show err)
            Right expression -> return expression
        ((resolved, _), status) <-
            Control.Monad.Trans.State.Strict.runStateT
                (Dhall.Import.loadWithShared parsed)
                (Dhall.Import.emptyStatus ".")
        checked <-
            Control.Monad.Trans.State.Strict.evalStateT
                ( Dhall.Import.typecheckWithAlreadyCheckedImportsBounded
                    (Just 80)
                    Dhall.Context.empty
                    parsed
                )
                status
        case checked of
            Just (Right Eval.QuotedCut) -> return ()
            Just (Right (Eval.QuotedComplete _)) ->
                assertFailure "compositional type quoting should stop at the budget"
            Just (Left err) ->
                assertFailure (show err)
            Nothing ->
                assertFailure "compositional type-checking should succeed for a record literal"
        loaded <-
            Control.Monad.Trans.State.Strict.evalStateT
                (Dhall.Import.typecheckLoadedBounded (Just 80) parsed resolved)
                status
        case loaded of
            Right Eval.QuotedCut ->
                return ()
            Right (Eval.QuotedComplete _) ->
                assertFailure "typecheckLoadedBounded should report a cut quote"
            Left err ->
                assertFailure (show err)

truncatedRenderingEndsWithEllipsis :: TestTree
truncatedRenderingEndsWithEllipsis = testCase "truncation ends with an ellipsis" $ do
    expr <- case Parser.exprFromText mempty source of
        Left err -> assertFailure (show err)
        Right parsed -> return (Core.denote parsed)
    let doc = Pretty.prettyCharacterSet Pretty.ASCII expr
        full = case Bounded.prettyBounded (maxBound :: Int) doc of
            Complete text -> text
            Truncated text -> text
    assertBool "fixture is long enough to truncate" (Text.length full > 40)
    for_ [3, 5, 8, 17, 40 :: Int] $ \budget ->
        case Bounded.prettyBounded budget doc of
            Truncated text -> do
                assertBool (show budget <> " should end with ellipsis: " <> show text) (Text.isSuffixOf "…" text)
                let body = Text.dropEnd 1 text
                assertBool (show budget <> " should be a prefix: " <> show text) (Text.isPrefixOf body full)
                assertBool (show budget <> " should not continue after the ellipsis") (not (Text.isInfixOf "…" body))
                assertBool
                    (show budget <> " truncated text should fit in the UTF-8 budget")
                    (Bounded.utf8Bytes text <= budget)
            other ->
                assertFailure (show budget <> " expected Truncated, got " <> show other)
    case Bounded.prettyBounded 1 doc of
        Truncated text ->
            text @?= ""
        other ->
            assertFailure ("a 1-byte cap cannot hold the marker, got " <> show other)
  where
    source =
        "{ parameters.type = \"pd-ssd\"\n\
        \, ClusterRole.backend = { name = \"backend\", namespace = Some \"ns\" }\n\
        \, StorageClass.sourcegraph = { provisioner = \"kubernetes.io/gce-pd\" }\n\
        \}"

utf8BudgetCountsBytes :: TestTree
utf8BudgetCountsBytes = testCase "output cap counts UTF-8 bytes" $ do
    let source = "\"éééééééé\""
    expr <- parseExpr source
    let doc = Pretty.prettyCharacterSet Pretty.Unicode expr
        full = case Bounded.prettyBounded (maxBound :: Int) doc of
            Complete text -> text
            Truncated text -> text
        bytes = Bounded.utf8Bytes full
    assertBool ("fixture should exceed 10 UTF-8 bytes, got " <> show bytes) (bytes > 10)
    assertBool "character count can understate the UTF-8 size" (Text.length full <= 10 || bytes > Text.length full)
    case Bounded.prettyBounded 10 doc of
        Truncated text -> do
            assertBool "truncated UTF-8 text ends with the marker" (Text.isSuffixOf "…" text)
            assertBool "truncated UTF-8 text fits in 10 bytes" (Bounded.utf8Bytes text <= 10)
            let body = Text.dropEnd 1 text
            assertBool "truncation must not split a UTF-8 character" (Text.isPrefixOf body full)
        Complete text ->
            assertFailure ("10-byte cap should truncate an 8-é literal, got " <> show text)

truncatedMarkerFitsInBudget :: TestTree
truncatedMarkerFitsInBudget = testCase "truncated marker is included in the byte cap" $ do
    expr <- parseExpr "{ a = 1, b = 2, c = 3 }"
    let doc = Pretty.prettyCharacterSet Pretty.ASCII expr
    for_ [3, 4, 6, 9 :: Int] $ \budget ->
        case Bounded.prettyBounded budget doc of
            Truncated text ->
                assertBool
                    (show budget <> " includes marker within cap: " <> show (Bounded.utf8Bytes text, text))
                    (Bounded.utf8Bytes text <= budget && Text.isSuffixOf "…" text)
            Complete text ->
                assertFailure (show budget <> " expected truncation, got " <> show text)

exactFitNewlineIsComplete :: TestTree
exactFitNewlineIsComplete = testCase "an exact-fit newline is not truncated" $ do
    expr <- parseExpr "True"
    let doc = Pretty.prettyCharacterSet Pretty.ASCII expr <> Prettyprinter.pretty ("\n" :: Text.Text)
        full = case Bounded.prettyBounded (maxBound :: Int) doc of
            Complete text -> text
            Truncated text -> text
        bytes = Bounded.utf8Bytes full
    case Bounded.prettyBounded bytes doc of
        Complete text ->
            text @?= full
        Truncated text ->
            assertFailure ("exact-fit document was truncated: " <> show text)

quoteCutoffHonorsBudget :: TestTree
quoteCutoffHonorsBudget = testCase "a quote cutoff marker fits in the UTF-8 cap" $ do
    Bounded.cutoffDisplay (Just 1) @?= ""
    Bounded.cutoffDisplay (Just 2) @?= ""
    Bounded.cutoffDisplay (Just 3) @?= "…"
    Bounded.utf8Bytes (Bounded.cutoffDisplay (Just 3)) @?= 3
    Bounded.cutoffDisplay Nothing @?= "…"

quoteCutoffIsNotPrintedSyntax :: TestTree
quoteCutoffIsNotPrintedSyntax = testCase "a quote cutoff contains no Dhall syntax" $ do
    expr <- parseExpr "{ a = 1 }"
    let value = Eval.eval Eval.Empty (Core.denote expr)
    Eval.quoteBounded 8 Eval.EmptyNames value @?= Eval.QuotedCut
    Eval.quoteBounded 100 Eval.EmptyNames value @?=
        Eval.QuotedComplete (Eval.quote Eval.EmptyNames value)

bytesQuoteBudget :: TestTree
bytesQuoteBudget = testCase "bytes quotation accounts for two hex digits per byte" $ do
    expr <- parseExpr ("0x\"" <> Text.replicate 40 "ff" <> "\"")
    let value = Eval.eval Eval.Empty (Core.denote expr)
    Eval.quoteBounded 10 Eval.EmptyNames value @?= Eval.QuotedCut
    Eval.quoteBounded 83 Eval.EmptyNames value @?= Eval.QuotedCut
    Eval.quoteBounded 84 Eval.EmptyNames value @?=
        Eval.QuotedComplete (Eval.quote Eval.EmptyNames value)

primitiveQuoteBudgets :: TestTree
primitiveQuoteBudgets =
    Test.Tasty.testGroup "primitive literal quote budgets"
        (map atPrintedSize ["2026-12-31", "23:59:59", "23:59:59.000000000001", "+01:30", "1.23456789012345"])
  where
    atPrintedSize source = testCase (Text.unpack source) $ do
        expr <- parseExpr source
        let value = Eval.eval Eval.Empty (Core.denote expr)
            literal = Eval.quote Eval.EmptyNames value
            width = Bounded.utf8Bytes source
        Eval.quoteBounded (width - 1) Eval.EmptyNames value @?= Eval.QuotedCut
        Eval.quoteBounded width Eval.EmptyNames value @?= Eval.QuotedComplete literal

cancelledLimitCleansUp :: TestTree
cancelledLimitCleansUp = testCase "cancelling a limited action stops its workers" $ do
    started <- getMonotonicTime
    worker <- forkIO $
        void $ Bounded.runLimited Nothing (Just 5000000) (threadDelay 5000000)
    threadDelay 20000
    killThread worker
    result <- Bounded.runLimited Nothing (Just 1000000) (return ())
    elapsed <- fmap (subtract started) getMonotonicTime
    case result of
        Right () ->
            assertBool ("cleanup should not stall the next limit: " <> show elapsed) (elapsed < 2)
        Left reason ->
            assertFailure (show reason)

cliOutputFileUnchangedOnRefusal :: TestTree
cliOutputFileUnchangedOnRefusal = testCase "CLI refusal leaves output files unchanged" $
    withSystemTempDirectory "dhall-bounded-cli" $ \dir -> do
        let input = dir <> "/in.dhall"
            fresh = dir <> "/fresh.dhall"
            existing = dir <> "/existing.dhall"
        Text.IO.writeFile input "{ a = 1 }\n"
        Text.IO.writeFile existing "keep-me\n"
        refuseFile input fresh
        existsFresh <- Directory.doesFileExist fresh
        assertBool "a refused new output file should not be created" (not existsFresh)
        refuseFile input existing
        kept <- Text.IO.readFile existing
        kept @?= "keep-me\n"
        outcome <- runCli ["--max-output-size=8", "--file", input]
        case outcome of
            Left (ExitFailure _) ->
                return ()
            other ->
                assertFailure ("stdout refusal should fail, got " <> show other)
  where
    refuseFile input output = do
        outcome <- runCli ["--max-output-size=8", "--output", output, "--file", input]
        case outcome of
            Left (ExitFailure _) ->
                return ()
            Left ExitSuccess ->
                assertFailure "expected unsuccessful exit"
            Right () ->
                assertFailure "expected the output cap to refuse the write"

cliAllocationAndTimeLimits :: TestTree
cliAllocationAndTimeLimits = testCase "CLI allocation and time limits apply alone and together" $
    withSystemTempDirectory "dhall-bounded-cli-limits" $ \dir -> do
        let input = dir <> "/in.dhall"
            slow = dir <> "/slow.dhall"
        Text.IO.writeFile input "1\n"
        Text.IO.writeFile slow "Natural/fold 100000 Natural (\\(x : Natural) -> x + 1) 0\n"
        expectLimitFailure ["--max-allocation=0", "--file", input]
        expectLimitFailure ["--max-allocation=0", "--max-evaluation-time=1", "--file", input]
        expectLimitFailure ["--max-evaluation-time=0", "--file", slow]
        expectLimitFailure ["--max-allocation=0", "--max-output-size=100", "type", "--file", input]
        expectLimitFailure ["--max-allocation=0", "normalize", "--file", input]
        expectLimitFailure ["--max-allocation=0", "--cse", "normalize", "--file", input]
        expectLimitFailure ["--max-allocation=0", "--cse", "type", "--file", input]
  where
    expectLimitFailure args = do
        outcome <- runCli args
        case outcome of
            Left (ExitFailure _) ->
                return ()
            other ->
                assertFailure (show args <> " should hit a work limit, got " <> show other)

cliUncappedRenderHonorsAllocation :: TestTree
cliUncappedRenderHonorsAllocation =
    testCase "allocation covers CSE and layout even without an output cap" $
        withSystemTempDirectory "dhall-bounded-cli-render" $ \dir -> do
            let input = dir <> "/wide.dhall"
                rows =
                    Text.intercalate ", "
                        [ "\"" <> Text.replicate 45 "x" <> Text.pack (show i) <> "\""
                        | i <- [0 .. 499 :: Int]
                        , _ <- [1, 2 :: Int]
                        ]
            Text.IO.writeFile input ("[ " <> rows <> " ]\n")
            -- This budget is large enough to normalize, but not large enough
            -- to finish CSE and layout of the duplicated literals.
            expectLimitFailure ["--max-allocation=4000000", "--cse", "normalize", "--file", input]
            expectLimitFailure
                [ "--max-allocation=4000000"
                , "--max-output-size=200000"
                , "--cse"
                , "normalize"
                , "--file"
                , input
                ]
  where
    expectLimitFailure args = do
        outcome <- runCli args
        case outcome of
            Left (ExitFailure _) ->
                return ()
            other ->
                assertFailure (show args <> " should hit a work limit, got " <> show other)

cliAllocationCoversTypecheck :: TestTree
cliAllocationCoversTypecheck =
    testCase "default CLI arms allocation before type-checking or progress logs" $ do
        let input = "List/length Natural [ 1, 2, 3 ]\n"
            args = ["--log-typecheck", "--log-nf"]
        (success, full, logs) <- invokeCli args input
        success @?= ExitSuccess
        full @?= "3\n"
        assertBool logs ("Typechecking" `isInfixOf` logs && "Normalizing" `isInfixOf` logs)
        for_ [[], ["--max-evaluation-time=10"]] $ \timeArgs -> do
            result <- invokeCli (args <> ["--max-allocation=0"] <> timeArgs) input
            result @?= (ExitFailure 1, "", "Error: evaluation exceeded --max-allocation\n")

cliResolveDecodeLimits :: TestTree
cliResolveDecodeLimits =
    testCase "resolve and decode guard their rendered output" $ do
        let input = "[ \"abcdefghijklmnopqrstuvwxyz\", \"abcdefghijklmnopqrstuvwxyz\" ]\n"
            compact = "let _1 = \"abcdefghijklmnopqrstuvwxyz\" in [ _1, _1 ]\n"
        (encoded, cborJson, err) <- invokeCli ["encode", "--json"] input
        assertBool err (encoded == ExitSuccess)
        for_ [ (["resolve"], input), (["decode", "--json"], cborJson) ] $ \(subcommand, source) -> do
            result <- invokeCli (["--cse"] <> subcommand) source
            result @?= (ExitSuccess, compact, "")
            for_ [ (["--max-allocation=0"], "--max-allocation")
                 , (["--max-evaluation-time=0"], "--max-evaluation-time")
                 , (["--max-allocation=0", "--max-evaluation-time=10"], "--max-allocation")
                 ] $ \(limits, flag) -> do
                refused <- invokeCli (["--cse"] <> limits <> subcommand) source
                refused @?= (ExitFailure 1, "", "Error: evaluation exceeded " <> flag <> "\n")
        quiet <- invokeCli ["--max-allocation=0", "decode", "--json", "--quiet"] cborJson
        quiet @?= (ExitSuccess, "", "")

cliQuoteCutoffStdout :: TestTree
cliQuoteCutoffStdout = testCase "CLI publishes only the cutoff marker and newline" $ do
    result <- invokeCli ["--max-output-size=8"] "{ a = 1 }\n"
    result @?= (ExitFailure 1, "…\n", "Error: normal form exceeded --max-output-size\n")

-- Re-execute the test binary to capture the real CLI streams without
-- changing the standard handles used by other tests.
invokeCli :: [String] -> String -> IO (ExitCode, String, String)
invokeCli args input = do
    executable <- getExecutablePath
    readProcessWithExitCode executable ("--dhall-cli-test-worker" : args) input

runAsCliWorker :: IO Bool
runAsCliWorker = do
    args <- getArgs
    case args of
        "--dhall-cli-test-worker" : cliArgs -> withArgs cliArgs Main.main >> return True
        _ -> return False

runCli :: [String] -> IO (Either ExitCode ())
runCli args =
    case execParserPure defaultPrefs parserInfoOptions args of
        Success opts -> do
            outcome <- try (command opts)
            case outcome of
                Left err ->
                    return (Left err)
                Right () ->
                    return (Right ())
        Failure failure ->
            assertFailure ("CLI parse failed: " <> show (renderFailure failure "dhall"))
        CompletionInvoked _ ->
            assertFailure "CLI parse invoked completion"

parseExpr :: Text.Text -> IO (Core.Expr Parser.Src Core.Import)
parseExpr source =
    case Parser.exprFromText mempty source of
        Left err -> assertFailure (show err)
        Right parsed -> return parsed
