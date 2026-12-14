{-# LANGUAGE OverloadedStrings #-}

-- | Normalization, typechecking, and semantic hashing agree when several
-- threads run them at once. A timeout turns a blackhole or livelock into a
-- failure instead of a hang.
module Dhall.Test.Concurrency (tests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.DeepSeq (force)
import Control.Exception (SomeException, bracket, displayException, evaluate, try)
import Control.Monad (replicateM, replicateM_)
import Data.Text (Text)
import Data.Void (Void)
import GHC.Conc (getNumCapabilities, setNumCapabilities)
import System.Directory (doesFileExist)
import System.Timeout (timeout)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import qualified Data.Text.IO as Text.IO
import qualified Dhall.Core as Core
import qualified Dhall.Import as Import
import qualified Dhall.Parser as Parser
import qualified Dhall.TypeCheck as TypeCheck
import qualified Test.Tasty

tests :: TestTree
tests =
    Test.Tasty.testGroup "concurrency"
        [ concurrentResultsMatchSequential
        ]

-- | Church arithmetic, a Prelude-style list pipeline, and the large6 walk
-- list. All three are import-free, so the import cache is not part of the race.
expressions :: IO [Core.Expr Void Void]
expressions = do
    walk <- loadWalk
    mapM parseClosed
        [ church
        , preludeList
        , walk
        ]

church :: Text
church =
    "Natural/fold 8 (Natural → Natural)\n\
    \(λ(s : Natural → Natural) → λ(n : Natural) → s (s n))\n\
    \(λ(n : Natural) → n + 1)\n\
    \0\n"

preludeList :: Text
preludeList =
    "let xs = [ 1, 2, 3, 4, 5, 6, 7, 8 ]\n\
    \in  List/reverse Natural\n\
    \      ( List/map Natural Natural\n\
    \          (λ(n : Natural) → if Natural/even n then n else n * 2)\n\
    \          xs\n\
    \      )\n"

loadWalk :: IO Text
loadWalk = do
    path <- findWalk
    Text.IO.readFile path
  where
    findWalk = do
        let candidates =
                [ "benchmark/evaluation/large6/slow/walk.dhall"
                , "dhall/benchmark/evaluation/large6/slow/walk.dhall"
                ]
        existing <- filterMDoes candidates
        case existing of
            path : _ -> return path
            [] -> fail "large6 walk fixture not found"

    filterMDoes [] = return []
    filterMDoes (path : rest) = do
        here <- doesFileExist path
        if here
            then fmap (path :) (filterMDoes rest)
            else filterMDoes rest

parseClosed :: Text -> IO (Core.Expr Void Void)
parseClosed source = do
    parsed <- Core.throws (Parser.exprFromText "(concurrency)" source)
    loaded <- Import.load parsed
    return (Core.denote loaded)

data Outcome = Outcome
    { normalized :: !(Core.Expr Void Void)
    , inferred :: !(Either String (Core.Expr Void Void))
    , semanticHash :: !Text
    } deriving (Eq, Show)

runOne :: Core.Expr Void Void -> IO Outcome
runOne expression = do
    normal <- evaluate (force (Core.normalize expression))
    inferredType <- evaluate $ force $
        case TypeCheck.typeOf expression of
            Left err -> Left (show err)
            Right typ -> Right typ
    hashed <- evaluate $ force $
        Import.hashExpressionToCode (Core.alphaNormalize normal)
    return (Outcome normal inferredType hashed)

concurrentResultsMatchSequential :: TestTree
concurrentResultsMatchSequential =
    testCase "normalize, typecheck, and hash agree across 8 threads" $ do
        exprs <- expressions
        sequential <- mapM runOne exprs
        -- The suite is linked -threaded and has no -rtsopts, so the test
        -- sets the capability count itself and puts the old count back.
        bracket getNumCapabilities setNumCapabilities $ \_ -> do
            setNumCapabilities 4
            result <- timeout (120 * 1000000) (rounds sequential exprs)
            case result of
                Nothing ->
                    assertFailure "timed out (possible blackhole or livelock)"
                Just () ->
                    return ()
  where
    rounds :: [Outcome] -> [Core.Expr Void Void] -> IO ()
    rounds sequential exprs =
        replicateM_ 20 (oneRound sequential exprs)

    oneRound :: [Outcome] -> [Core.Expr Void Void] -> IO ()
    oneRound sequential exprs = do
        vars <- replicateM threadCount newEmptyMVar
        mapM_ (forkWorker exprs) vars
        outcomes <- mapM takeMVar vars
        mapM_ (check sequential) outcomes

    forkWorker exprs var =
        forkIO $ do
            outcome <- try (mapM runOne exprs)
            putMVar var (outcome :: Either SomeException [Outcome])

    check _ (Left ex) =
        assertFailure (displayException ex)
    check sequential (Right got) =
        got @?= sequential

    threadCount :: Int
    threadCount = 8
