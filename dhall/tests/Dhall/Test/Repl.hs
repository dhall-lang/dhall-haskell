{-# LANGUAGE CPP #-}

-- | Tests for @dhall repl@.
--
-- Each test runs this executable again as a child process with piped standard
-- handles. That is the non-terminal mode Haskeline uses for redirected input.
-- The child is used instead of 'hDuplicateTo' because, on Windows, GHC cannot
-- retarget the process standard handles onto an anonymous pipe ("handles are
-- incompatible").
--
-- On Windows, Haskeline encodes that redirected prompt with the console code
-- page (@GetConsoleCP@), and characters outside the page become @?@. The child
-- switches the console to the UTF-8 code page for the session so @⊢@ is
-- preserved. An interactive console is unaffected: Haskeline writes that with
-- @WriteConsoleW@.

module Dhall.Test.Repl
    ( tests
    , runAsReplWorker
    ) where

import Control.Concurrent
    ( forkFinally
    , newEmptyMVar
    , putMVar
    , takeMVar
    )
import Control.Exception
    ( SomeException
#ifdef mingw32_HOST_OS
    , bracket
#endif
    , displayException
    , evaluate
    )
import Data.List (findIndex, isInfixOf, isPrefixOf, tails)
import Dhall.Pretty (CharacterSet (..))
import System.Environment (getEnvironment, getExecutablePath, lookupEnv)
import Text.Read (readMaybe)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO
    ( Handle
    , hClose
    , hGetContents
    , hPutStr
    , hSetBuffering
    , hSetEncoding
    , hSetNewlineMode
    , noNewlineTranslation
    , stderr
    , stdin
    , stdout
    , utf8
    )
import System.Process
    ( CreateProcess (..)
    , StdStream (..)
    , createProcess
    , proc
    , terminateProcess
    , waitForProcess
    )
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import qualified Dhall.Core
import qualified Dhall.Import
import qualified Dhall.Repl
import qualified System.Directory as Directory
import qualified System.IO as IO
import qualified System.IO.Temp as Temp
#ifdef mingw32_HOST_OS
import System.Win32.Console
    ( getConsoleCP
    , getConsoleOutputCP
    , setConsoleCP
    , setConsoleOutputCP
    )
#endif

-- | Plain output of one REPL session, plus any files it wrote in its working
-- directory (including @.history@).
data Session = Session
    { sessionOutput :: String
    , sessionFiles :: [(FilePath, String)]
    }

tests :: TestTree
tests =
    testGroup "repl"
        [ sessionCase "normalizes an expression and keeps going after a type error" Unicode
            "1 + True\n100 + 23\n:quit\n" $ \session -> do
                assertHas session "type error" "only works on"
                assertHas session "recovery" "\n123\n"
                assertBefore session "type error stays on screen" "only works on" "\n123\n"
                assertGoodbyeOnce session
        , sessionCase "infers types and accepts a unique command prefix" Unicode
            ":type 1\n:t Natural\n:quit\n" $ \session -> do
                assertHas session "type of 1" "Natural"
                assertHas session "prefix :t" "Type"
        , sessionCase "binds, saves, clears, and loads" Unicode
            ":let x = 1 + 1\n:save ctx.dhall\n:clear\nx\n:load ctx.dhall\nx\n:quit\n" $ \session -> do
                assertHas session "binding" "x : Natural"
                assertHas session "saved message" "Context saved to `ctx.dhall`"
                assertHas session "cleared binding" "Unbound variable: x"
                assertHas session "loaded message" "Loaded `ctx.dhall`"
                assertBefore session "clear happens before load" "Unbound variable: x" "Loaded `ctx.dhall`"
                saved <- fileText session "ctx.dhall"
                assertBool ("saved file should contain the normalized binding\n" <> saved)
                    (":let x = 2" `isInfixOf` saved)
                assertHas session "loaded value" "\n2\n"
        , sessionCase "saves every binding when :save has no file name" Unicode
            ":let x = 1\n:save\n:quit\n" $ \session -> do
                saved <- fileText session ".dhall-repl-0"
                assertBool ("default save file:\n" <> saved)
                    (":let x = 1" `isInfixOf` saved)
                assertHas session "default save message" "Context saved to `.dhall-repl-0`"
        , sessionCase "saves one expression" Unicode
            ":save out.dhall = 1 + 1\n:quit\n" $ \session -> do
                saved <- fileText session "out.dhall"
                assertBool ("expression file:\n" <> saved) ("2" `isInfixOf` saved)
                assertHas session "expression save message" "Expression saved to `out.dhall`"
        , sessionCase "hashes a normalized expression" Unicode
            ":hash 1\n:ha 1\n:quit\n" $ \session -> do
                let hash = "sha256:d60d8415e36e86dae7f42933d3b0c4fe3ca238f057fba206c7e9fbf5d784fe15"
                countOcc hash (sessionOutput session) @?= 2
        , sessionCase "checks a :let annotation" Unicode
            ":let x : Integer = 1\nx\n:quit\n" $ \session -> do
                assertHas session "annotation" "Expression doesn't match annotation"
                assertHas session "unbound after failed let" "Unbound variable: x"
        , sessionCase "explains a type error only while --explain is set" Unicode
            ":set --explain\n1 + True\n:unset --explain\n1 + True\n:quit\n" $ \session -> do
                countOcc "Explanation:" (sessionOutput session) @?= 1
                assertHas session "unset form still errors" "only works on"
        , sessionCaseWith "starts in explain mode when requested" Unicode True
            "1 + True\n:quit\n" $ \session ->
                assertHas session "initial explain" "Explanation:"
        , sessionCase "rejects unknown commands and bad :set arguments" Unicode
            ":nope\n:set\n:unset\n:load missing-file\n50 + 7\n:quit\n" $ \session -> do
                assertHas session "unknown command" "No such command :nope"
                assertHas session "bad set" ":set should be of the form `:set <command line option>`"
                assertHas session "bad unset" ":unset should be of the form `:unset <command line option>`"
                assertHas session "missing load" "does not exist"
                assertHas session "continues after load failure" "\n57\n"
        , sessionCase "prints help for every command" Unicode
            ":help\n:quit\n" $ \session ->
                mapM_ (\command -> assertHas session command (":" <> command))
                    [ "help", "paste", "type", "hash", "let", "clear"
                    , "load", "save", "set", "unset", "quit"
                    ]
        , sessionCase "reads a multi-line expression from :paste" Unicode
            ":paste\nlet x = 40\nin x + x\n" $ \session -> do
                assertHas session "paste banner" "Entering multi-line mode. Press <Ctrl-D> to finish."
                assertHas session "pasted expression" "\n80\n"
                assertGoodbyeOnce session
        , sessionCase "reads a multi-line :let from :paste" Unicode
            ":paste\n:let z = 1 + 1\n" $ \session -> do
                assertHas session "pasted let" "z : Natural"
                assertGoodbyeOnce session
        , sessionCase "ignores blank lines and reports a bare colon" Unicode
            "\n\n:\n1 + 1\n:quit\n" $ \session -> do
                assertHas session "bare colon" "Invalid input"
                assertHas session "expression after colon" "2"
        , sessionCase ":q quits before later input is read" Unicode
            "100 + 23\n:q\n99\n" $ \session -> do
                assertHas session "value before quit" "\n123\n"
                assertGoodbyeOnce session
                assertBool
                    ("input after :q was evaluated:\n" <> sessionOutput session)
                    (not ("99" `isInfixOf` sessionOutput session))
        , sessionCase "uses an ASCII prompt" ASCII
            "1 + 1\n:quit\n" $ \session -> do
                assertHas session "ascii prompt" "|- "
                assertBool
                    ("unicode prompt leaked into ascii mode:\n" <> sessionOutput session)
                    (not ("⊢" `isInfixOf` sessionOutput session))
        , sessionCase "uses a Unicode prompt" Unicode
            "1 + 1\n:quit\n" $ \session ->
                assertHas session "unicode prompt" "⊢"
        , sessionCase "loads a closed import and types a later binding" Unicode
            ":save child.dhall = 1\n./child.dhall\n:let x = 2\n:type x\n:quit\n" $ \session -> do
                assertHas session "imported value" "\n1\n"
                assertHas session "binding type" "Natural"
        , sessionCase "explains a closed import type error only while --explain is set" Unicode
            ":save child.dhall = 1\n:set --explain\n./child.dhall + True\n:unset --explain\n./child.dhall + True\n:quit\n" $ \session -> do
                countOcc "Explanation:" (sessionOutput session) @?= 1
                assertHas session "unset form still errors" "only works on"
        , sessionCase "creates a history file" Unicode
            "1 + 1\n:quit\n" $ \session ->
                assertBool
                    ("history file missing from " <> show (map fst (sessionFiles session)))
                    (".history" `elem` map fst (sessionFiles session))
        , sessionCase "keeps only the latest implicit it" Unicode
            "1\n2\nit\n:type it\n:type it@1\n:quit\n" $ \session -> do
                countOcc "\n1\n" (sessionOutput session) @?= 1
                countOcc "\n2\n" (sessionOutput session) @?= 2
                assertHas session "type of it" "Natural"
                assertHas session "no accumulated it" "Unbound variable"
                assertBefore session "it@1 is checked after it" "Natural" "Unbound variable"
        , sessionCase "implicit it shadows an explicit :let it" Unicode
            ":let it = 1\n2\nit\nit@1\n:quit\n" $ \session -> do
                assertHas session "explicit it" "it : Natural"
                assertHas session "implicit result" "\n2\n"
                assertHas session "shadowed explicit it" "\n1\n"
        , sessionCase "explicit x@1 still reaches a shadowed let" Unicode
            ":let x = 1\n:let x = True\nx\nx@1\n:quit\n" $ \session -> do
                assertHas session "inner x" "True"
                assertHas session "outer x" "\n1\n"
        , sessionCase ":clear drops named bindings and keeps implicit it" Unicode
            ":let x = 1\n42\n:clear\nx\nit\n:quit\n" $ \session -> do
                assertHas session "cleared named binding" "Unbound variable: x"
                countOcc "\n42\n" (sessionOutput session) @?= 2
        , sessionCase ":let captures the current implicit it" Unicode
            "1\n:let x = it\n2\nit\nx\n:quit\n" $ \session -> do
                assertHas session "captured it" "x : Natural"
                -- 1 is printed once, then x reprints the captured value.
                -- 2 is printed once, then it reprints the later result.
                -- Asking for x first would replace it, so it is checked first.
                countOcc "\n1\n" (sessionOutput session) @?= 2
                countOcc "\n2\n" (sessionOutput session) @?= 2
        , sessionCaseWithLimits "max output size truncates display and keeps the full it" Unicode
            limits { Dhall.Repl.replMaxOutputSize = Just 20 }
            "[1, 2, 3, 4, 5, 6, 7, 8, 9, 10]\n:type it\n:let x = it\nList/length Natural x\n:quit\n" $ \session -> do
                assertHas session "truncated display" "…"
                assertHas session "size error" "Error: output exceeded --max-output-size"
                assertHas session "full type" "List Natural"
                assertHas session "captured list type" "x : List Natural"
                assertHas session "captured length" "\n10\n"
                assertBool
                    ("truncated value leaked into it:\n" <> sessionOutput session)
                    (not ("Compiler bug" `isInfixOf` sessionOutput session))
        , sessionCaseWithLimits "CSE rewrites display and keeps the full it" Unicode
            limits { Dhall.Repl.replCSE = Just Dhall.Core.defaultCSEOptions }
            "let x = 1 in [ { a = x, b = x, c = x, d = x, e = x }, { a = x, b = x, c = x, d = x, e = x } ]\nList/length { a : Natural, b : Natural, c : Natural, d : Natural, e : Natural } it\n:quit\n" $ \session -> do
                assertHas session "CSE let" "let _1"
                assertHas session "length of the stored list" "\n2\n"
        , sessionCaseWithLimits "allocation alone covers :type" Unicode
            limits { Dhall.Repl.replMaxAllocation = Just 0 }
            ":type 1\n:quit\n" $ \session ->
                assertHas session "allocation error" "Error: evaluation exceeded --max-allocation"
        , sessionCaseWithLimits "allocation and output caps together still stop :type" Unicode
            limits
                { Dhall.Repl.replMaxAllocation = Just 0
                , Dhall.Repl.replMaxOutputSize = Just 100
                }
            ":type 1\n:quit\n" $ \session -> do
                assertHas session "allocation error" "Error: evaluation exceeded --max-allocation"
                assertBool
                    ("capped :type ignored the allocation limit:\n" <> sessionOutput session)
                    (not ("Natural" `isInfixOf` sessionOutput session))
        , sessionCaseWithLimits "allocation alone covers ordinary input" Unicode
            limits { Dhall.Repl.replMaxAllocation = Just 0 }
            "1\n:quit\n" $ \session ->
                assertHas session "allocation error" "Error: evaluation exceeded --max-allocation"
        , sessionCaseWithLimits "time alone covers :type" Unicode
            limits { Dhall.Repl.replMaxEvaluationTime = Just 0 }
            "Natural/fold 100000 Natural (\\(x : Natural) -> x + 1) 0\n:type 1\n:quit\n" $ \session ->
                assertHas session "time error" "Error: evaluation exceeded --max-evaluation-time"
        , sessionCaseWithLimits "allocation alone covers :hash" Unicode
            limits { Dhall.Repl.replMaxAllocation = Just 0 }
            ":hash 1\n:quit\n" $ \session -> do
                assertHas session "allocation error" "Error: evaluation exceeded --max-allocation"
                assertBool
                    ("capped :hash printed a digest:\n" <> sessionOutput session)
                    (not ("sha256:" `isInfixOf` sessionOutput session))
        , sessionCaseWithLimits "time alone covers :hash" Unicode
            limits { Dhall.Repl.replMaxEvaluationTime = Just 0 }
            ":hash 1\n:quit\n" $ \session ->
                assertHas session "time error" "Error: evaluation exceeded --max-evaluation-time"
        , sessionCaseWithLimits "successful :type still prints after work limits" Unicode
            limits { Dhall.Repl.replMaxAllocation = Just 100000000 }
            ":type 1\n:quit\n" $ \session ->
                assertHas session "printed type" "Natural"
        , sessionCaseWithLimits ":save writes complete output and ignores the display cap" Unicode
            limits { Dhall.Repl.replMaxOutputSize = Just 8 }
            ":save out.dhall = { a = 1 }\n:quit\n" $ \session -> do
                saved <- fileText session "out.dhall"
                assertBool ("saved file should contain the complete record\n" <> saved)
                    ("a = 1" `isInfixOf` saved || "a=" `isInfixOf` saved)
                assertBool ("saved file should not contain a truncation marker\n" <> saved)
                    (not ("…" `isInfixOf` saved))
                assertBool ("saved file should not contain the size diagnostic\n" <> saved)
                    (not ("max-output-size" `isInfixOf` saved))
        , sessionCaseWithLimits "quote cutoff marker fits a 3-byte cap" Unicode
            limits { Dhall.Repl.replMaxOutputSize = Just 3 }
            "1\n:quit\n" $ \session -> do
                assertHas session "cutoff marker" "…"
                assertHas session "size error" "Error: output exceeded --max-output-size"
        , sessionCaseWithLimits "quote cutoff omits the marker below 3 bytes" Unicode
            limits { Dhall.Repl.replMaxOutputSize = Just 1 }
            "1\n:quit\n" $ \session -> do
                assertHas session "size error" "Error: output exceeded --max-output-size"
                assertBool
                    ("a 1-byte cap printed the marker:\n" <> sessionOutput session)
                    (not ("…" `isInfixOf` sessionOutput session))
        , sessionCaseWithLimits "interrupted :save leaves an existing file unchanged" Unicode
            limits { Dhall.Repl.replMaxAllocation = Just 1000000 }
            ":save keep.dhall = \"keep-me\"\n:save keep.dhall = Natural/fold 1000000 Natural (\\(n : Natural) -> n + 1) 0\n:quit\n" $ \session -> do
                saved <- fileText session "keep.dhall"
                assertBool ("existing save was replaced:\n" <> saved) ("keep-me" `isInfixOf` saved)
                assertHas session "allocation error" "Error: evaluation exceeded --max-allocation"
        , testCase ":load reports a work-limit failure and keeps the previous context" $ do
            session <-
                runReplStartingWith
                    Unicode
                    False
                    limits { Dhall.Repl.replMaxAllocation = Just 200000 }
                    [ ("bindings", ":let x = Natural/fold 100000 Natural (\\(n : Natural) -> n + 1) 0\n") ]
                    ":let y = 2\n:load bindings\ny\n:save after\n:quit\n"
            assertHas session "allocation error" "Error: evaluation exceeded --max-allocation"
            assertHas session "previous binding survives" "\n2\n"
            assertBool
                ("load reported success after a refused binding:\n" <> sessionOutput session)
                (not ("Loaded" `isInfixOf` sessionOutput session))
            saved <- fileText session "after"
            assertBool ("failed load left a partial context:\n" <> saved)
                (not ("x =" `isInfixOf` saved || ":let x" `isInfixOf` saved))
        ]
  where
    limits = Dhall.Repl.noReplLimits

sessionCase :: String -> CharacterSet -> String -> (Session -> IO ()) -> TestTree
sessionCase name characterSet input assert =
    sessionCaseWith name characterSet False input assert

sessionCaseWith :: String -> CharacterSet -> Bool -> String -> (Session -> IO ()) -> TestTree
sessionCaseWith name characterSet explain input assert =
    testCase name $ do
        session <- runRepl characterSet explain Dhall.Repl.noReplLimits input
        assert session

sessionCaseWithLimits
    :: String
    -> CharacterSet
    -> Dhall.Repl.ReplLimits
    -> String
    -> (Session -> IO ())
    -> TestTree
sessionCaseWithLimits name characterSet limits input assert =
    testCase name $ do
        session <- runRepl characterSet False limits input
        assert session

-- | When this process was spawned by 'runRepl', run one REPL session and
-- return 'True'. Otherwise return 'False' so the test suite starts as usual.
runAsReplWorker :: IO Bool
runAsReplWorker = do
    mode <- lookupEnv "DHALL_REPL_TEST"
    case mode of
        Just "1" -> do
            requestedCharset <- lookupEnv "DHALL_REPL_TEST_CHARSET"
            explainName <- lookupEnv "DHALL_REPL_TEST_EXPLAIN"
            maxOutput <- lookupEnv "DHALL_REPL_TEST_MAX_OUTPUT_SIZE"
            maxAllocation <- lookupEnv "DHALL_REPL_TEST_MAX_ALLOCATION"
            maxTime <- lookupEnv "DHALL_REPL_TEST_MAX_EVALUATION_TIME"
            cseFlag <- lookupEnv "DHALL_REPL_TEST_CSE"
            charset <- case requestedCharset of
                Just "Unicode" -> pure Unicode
                Just "ASCII" -> pure ASCII
                other -> fail ("bad DHALL_REPL_TEST_CHARSET: " <> show other)
            explain <- case explainName of
                Just "1" -> pure True
                Just "0" -> pure False
                other -> fail ("bad DHALL_REPL_TEST_EXPLAIN: " <> show other)
            let limits =
                    Dhall.Repl.noReplLimits
                        { Dhall.Repl.replMaxOutputSize = maxOutput >>= readMaybe
                        , Dhall.Repl.replMaxAllocation = maxAllocation >>= readMaybe
                        , Dhall.Repl.replMaxEvaluationTime = maxTime >>= readMaybe
                        , Dhall.Repl.replCSE =
                            case cseFlag of
                                Just "1" -> Just Dhall.Core.defaultCSEOptions
                                Nothing -> Nothing
                                Just other ->
                                    error ("bad DHALL_REPL_TEST_CSE: " <> other)
                        }
            mapM_ prepareHandle [stdin, stdout, stderr]
            withUtf8ConsoleCodePage
                (Dhall.Repl.repl
                    charset
                    explain
                    limits
                    Dhall.Import.AllowRemoteImports
                )
            pure True
        _ ->
            pure False
  where
    prepareHandle handle = do
        hSetEncoding handle utf8
        hSetNewlineMode handle noNewlineTranslation
        hSetBuffering handle IO.LineBuffering

-- | Code page 65001 is UTF-8. Haskeline's Windows pipe backend calls
-- @GetConsoleCP@ and encodes the prompt with @WideCharToMultiByte@, which
-- substitutes @?@ for characters the page cannot represent.
#ifdef mingw32_HOST_OS
withUtf8ConsoleCodePage :: IO a -> IO a
withUtf8ConsoleCodePage action =
    bracket saveAndSet restore (const action)
  where
    utf8CodePage = 65001
    saveAndSet = do
        oldInput <- getConsoleCP
        oldOutput <- getConsoleOutputCP
        setConsoleCP utf8CodePage
        setConsoleOutputCP utf8CodePage
        pure (oldInput, oldOutput)
    restore (oldInput, oldOutput) = do
        setConsoleCP oldInput
        setConsoleOutputCP oldOutput
#else
withUtf8ConsoleCodePage :: IO a -> IO a
withUtf8ConsoleCodePage = id
#endif

runRepl :: CharacterSet -> Bool -> Dhall.Repl.ReplLimits -> String -> IO Session
runRepl characterSet explain limits input =
    runReplStartingWith characterSet explain limits [] input

runReplStartingWith
    :: CharacterSet
    -> Bool
    -> Dhall.Repl.ReplLimits
    -> [(FilePath, String)]
    -> String
    -> IO Session
runReplStartingWith characterSet explain limits seedFiles input =
    Temp.withSystemTempDirectory "dhall-repl-test" $ \dir -> do
        mapM_ (\(name, contents) -> writeFile (dir </> name) contents) seedFiles
        self <- getExecutablePath
        env0 <- getEnvironment
        let maxOutputEnv =
                case Dhall.Repl.replMaxOutputSize limits of
                    Nothing -> []
                    Just nbytes ->
                        [("DHALL_REPL_TEST_MAX_OUTPUT_SIZE", show nbytes)]
            cseEnv =
                case Dhall.Repl.replCSE limits of
                    Nothing -> []
                    Just _ -> [("DHALL_REPL_TEST_CSE", "1")]
            allocationEnv =
                case Dhall.Repl.replMaxAllocation limits of
                    Nothing -> []
                    Just nbytes ->
                        [("DHALL_REPL_TEST_MAX_ALLOCATION", show nbytes)]
            timeEnv =
                case Dhall.Repl.replMaxEvaluationTime limits of
                    Nothing -> []
                    Just seconds ->
                        [("DHALL_REPL_TEST_MAX_EVALUATION_TIME", show seconds)]
            processEnv =
                [ ("DHALL_REPL_TEST", "1")
                , ("DHALL_REPL_TEST_CHARSET", charsetName characterSet)
                , ("DHALL_REPL_TEST_EXPLAIN", if explain then "1" else "0")
                ]
                ++ maxOutputEnv
                ++ allocationEnv
                ++ timeEnv
                ++ cseEnv
                ++ filter (not . isReplTestVar . fst) env0
        pipes <-
            createProcess
                (proc self [])
                    { std_in = CreatePipe
                    , std_out = CreatePipe
                    , std_err = CreatePipe
                    , cwd = Just dir
                    , env = Just processEnv
                    }
        (inWrite, outRead, errRead, processHandle) <- case pipes of
            (Just inH, Just outH, Just errH, processH) ->
                pure (inH, outH, errH, processH)
            _ ->
                fail "createProcess did not return standard-handle pipes"
        mapM_ prepareParentHandle [inWrite, outRead, errRead]
        outputVar <- newEmptyMVar
        errorVar <- newEmptyMVar
        _ <- forkFinally (forceContents outRead) (putText outputVar)
        _ <- forkFinally (forceContents errRead) (putText errorVar)
        hPutStr inWrite input
        hClose inWrite
        finished <- timeout (20 * 1000000) (waitForProcess processHandle)
        code <- case finished of
            Nothing -> do
                terminateProcess processHandle
                _ <- waitForProcess processHandle
                pure Nothing
            Just exitCode ->
                pure (Just exitCode)
        stdoutText <- takeMVar outputVar
        stderrText <- takeMVar errorVar
        let output = filter (/= '\r') (stripAnsi (stdoutText ++ stderrText))
        case code of
            Nothing ->
                fail ("dhall repl timed out\n" <> output)
            Just ExitSuccess -> do
                names <- Directory.listDirectory dir
                files <- mapM (readSessionFile dir) names
                pure Session
                    { sessionOutput = output
                    , sessionFiles = files
                    }
            Just exitCode ->
                fail
                    ( "dhall repl exited with "
                        <> show exitCode
                        <> "\n"
                        <> output
                    )
  where
    prepareParentHandle handle = do
        hSetEncoding handle utf8
        hSetNewlineMode handle noNewlineTranslation

    putText var result =
        putMVar var $ case result of
            Right text -> text
            Left exc ->
                "failed to read repl output: " <> displayException (exc :: SomeException)

charsetName :: CharacterSet -> String
charsetName Unicode = "Unicode"
charsetName ASCII = "ASCII"

isReplTestVar :: String -> Bool
isReplTestVar name =
    name
        `elem` [ "DHALL_REPL_TEST"
               , "DHALL_REPL_TEST_CHARSET"
               , "DHALL_REPL_TEST_EXPLAIN"
               , "DHALL_REPL_TEST_MAX_OUTPUT_SIZE"
               , "DHALL_REPL_TEST_MAX_ALLOCATION"
               , "DHALL_REPL_TEST_MAX_EVALUATION_TIME"
               , "DHALL_REPL_TEST_CSE"
               ]

readSessionFile :: FilePath -> FilePath -> IO (FilePath, String)
readSessionFile dir name = do
    let path = dir </> name
    isFile <- Directory.doesFileExist path
    if not isFile
        then pure (name, "")
        else do
            contents <- IO.readFile path
            _ <- evaluate (length contents)
            pure (name, contents)

forceContents :: Handle -> IO String
forceContents handle = do
    contents <- hGetContents handle
    _ <- evaluate (length contents)
    pure contents

fileText :: Session -> FilePath -> IO String
fileText session name =
    case lookup name (sessionFiles session) of
        Just text -> pure text
        Nothing ->
            assertFailure
                ("missing " <> name <> " in " <> show (map fst (sessionFiles session)))

assertHas :: Session -> String -> String -> IO ()
assertHas session label needle =
    assertBool
        (label <> "\nmissing: " <> needle <> "\noutput:\n" <> sessionOutput session)
        (needle `isInfixOf` sessionOutput session)

assertBefore :: Session -> String -> String -> String -> IO ()
assertBefore session label earlier later = do
    assertHas session label earlier
    assertHas session label later
    let output = sessionOutput session
    case (substringIndex earlier output, substringIndex later output) of
        (Just i, Just j) ->
            assertBool
                (label <> "\nexpected " <> earlier <> " before " <> later <> "\n" <> output)
                (i < j)
        _ ->
            assertFailure label

assertGoodbyeOnce :: Session -> IO ()
assertGoodbyeOnce session =
    countOcc "Goodbye." (sessionOutput session) @?= 1

countOcc :: String -> String -> Int
countOcc needle haystack
    | null needle = 0
    | otherwise = length (filter (needle `isPrefixOf`) (tails haystack))

substringIndex :: String -> String -> Maybe Int
substringIndex needle haystack =
    findIndex (needle `isPrefixOf`) (tails haystack)

stripAnsi :: String -> String
stripAnsi [] = []
stripAnsi ('\ESC' : '[' : rest) =
    stripAnsi (drop 1 (dropWhile (/= 'm') rest))
stripAnsi (char : rest) = char : stripAnsi rest
