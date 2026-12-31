{-# LANGUAGE OverloadedStrings #-}

-- | Cold hashed-import fixtures: a compact library whose unused field has a
-- large normal form, and a caller whose result stays small.
module Bench.FrozenImport
    ( benchmarks
    ) where

import Control.Exception (bracket, throw)
import Control.Monad (when)
import Control.Monad.Trans.State.Strict (runStateT)
import Data.Void (Void)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import Test.Tasty.Bench

import Bench.Common (couldMatch, say, timed)

import qualified Data.ByteString.Lazy as ByteString.Lazy
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import qualified Dhall.Binary as Binary
import qualified Dhall.Core as Core
import qualified Dhall.Import as Import
import qualified Dhall.Parser as Parser
import qualified System.Directory as Directory
import qualified System.IO.Temp as Temp

benchmarks :: Maybe String -> IO [Benchmark]
benchmarks mPattern
    | not (wanted mPattern) = do
        say "Skipping frozen_import (does not match pattern)"
        pure []
    | otherwise = do
        libraryText <- timed "frozen_import: read library" $
            Text.IO.readFile libraryPath
        smallText <- timed "frozen_import: read small library" $
            Text.IO.readFile smallLibraryPath
        library <- parse "library" libraryText
        smallLibrary <- parse "library-small" smallText
        resolvedLibrary <- timed "frozen_import: resolve library" $
            Import.loadRelativeTo directory Import.IgnoreSemanticCache library
        resolvedSmall <-
            Import.loadRelativeTo directory Import.IgnoreSemanticCache smallLibrary
        let denoted = Core.denote resolvedLibrary :: Core.Expr Void Void
            smallDenoted = Core.denote resolvedSmall :: Core.Expr Void Void
            hashCode =
                Import.hashExpressionToCode
                    (Core.alphaNormalize (Core.normalize denoted))
            smallHash =
                Import.hashExpressionToCode
                    (Core.alphaNormalize (Core.normalize smallDenoted))
        caller <- parse "caller" (callerSource hashCode False)
        consume <- parse "consume" (callerSource hashCode True)
        smallCaller <- parse "small-caller" (smallCallerSource smallHash)
        say $ "  frozen_import: hash " <> Text.unpack hashCode
        warmHome <- warmCache caller hashCode
        pure
            [ bgroup "frozen_import"
                [ bgroup "verify"
                    [ bench "current" (nf currentBytes denoted)
                    , bench "fused" (nf Binary.encodeNormalForm denoted)
                    ]
                , bgroup "verify_small"
                    [ bench "current" (nf currentBytes smallDenoted)
                    , bench "fused" (nf Binary.encodeNormalForm smallDenoted)
                    ]
                , bench "cold" (nfAppIO (loadCold caller) ())
                , bench "cold_consume_f" (nfAppIO (loadCold consume) ())
                , bench "cold_small" (nfAppIO (loadCold smallCaller) ())
                , bench "cold_eval" (nfAppIO (evalCold caller) ())
                , bench "cold_eval_consume_f" (nfAppIO (evalCold consume) ())
                , bench "warm" (nfAppIO (loadWarm caller warmHome) ())
                ]
            ]

wanted :: Maybe String -> Bool
wanted mPattern =
    any (couldMatch mPattern)
        [ "frozen_import"
        , "frozen_import.verify"
        , "frozen_import.verify.current"
        , "frozen_import.verify.fused"
        , "frozen_import.verify_small"
        , "frozen_import.cold"
        , "frozen_import.cold_consume_f"
        , "frozen_import.cold_small"
        , "frozen_import.cold_eval"
        , "frozen_import.cold_eval_consume_f"
        , "frozen_import.warm"
        ]

directory :: FilePath
directory = "benchmark/evaluation/frozen_import"

libraryPath :: FilePath
libraryPath = directory </> "library.dhall"

smallLibraryPath :: FilePath
smallLibraryPath = directory </> "library-small.dhall"

parse :: String -> Text.Text -> IO (Core.Expr Parser.Src Core.Import)
parse name text =
    either throw pure (Parser.exprFromText name text)

currentBytes :: Core.Expr Void Void -> ByteString.Lazy.ByteString
currentBytes expression =
    Binary.encodeExpression
        (Core.alphaNormalize (Core.normalize expression) :: Core.Expr Void Void)

callerSource :: Text.Text -> Bool -> Text.Text
callerSource hashCode consumeF =
    if consumeF
        then
            "let lib = ./library.dhall "
                <> hashCode
                <> " in lib.f 0\n"
        else
            "let lib = ./library.dhall "
                <> hashCode
                <> " in lib.g (lib.h 123) (lib.h 456)\n"

smallCallerSource :: Text.Text -> Text.Text
smallCallerSource hashCode =
    "let lib = ./library-small.dhall "
        <> hashCode
        <> " in lib.g (lib.h 123) (lib.h 456)\n"

loadCold :: Core.Expr Parser.Src Core.Import -> () -> IO (Core.Expr Parser.Src Void)
loadCold parsed () =
    withFreshCacheHome $
        Import.loadRelativeTo directory Import.UseSemanticCache parsed

evalCold
    :: Core.Expr Parser.Src Core.Import
    -> ()
    -> IO (Core.Expr Parser.Src Void)
evalCold parsed () =
    withFreshCacheHome $ do
        ((_, shared), status) <-
            runStateT
                (Import.loadWithShared parsed)
                (Import.emptyStatus directory)
                    { Import._keepVerifiedSource = True }
        pure (Import.normalizeLoaded status shared)

-- | Warm the semantic cache once.  The directory lives for the rest of the
-- process so timed samples measure a cache hit.
warmCache
    :: Core.Expr Parser.Src Core.Import
    -> Text.Text
    -> IO FilePath
warmCache parsed hashCode = do
    tmp <- Directory.getTemporaryDirectory
    cacheHome <- Temp.createTempDirectory tmp "dhall-frozen-import-warm"
    original <- lookupEnv "XDG_CACHE_HOME"
    bracket
        (setEnv "XDG_CACHE_HOME" cacheHome)
        (\_ -> restore original)
        ( \_ -> do
            _ <- Import.loadRelativeTo directory Import.UseSemanticCache parsed
            cacheFile <- semanticCacheFile hashCode
            exists <- Directory.doesFileExist cacheFile
            when (not exists) $
                fail ("warm fixture did not write " <> cacheFile)
        )
    pure cacheHome
  where
    restore Nothing = unsetEnv "XDG_CACHE_HOME"
    restore (Just value) = setEnv "XDG_CACHE_HOME" value

loadWarm
    :: Core.Expr Parser.Src Core.Import
    -> FilePath
    -> ()
    -> IO (Core.Expr Parser.Src Void)
loadWarm parsed cacheHome () = do
    original <- lookupEnv "XDG_CACHE_HOME"
    bracket
        (setEnv "XDG_CACHE_HOME" cacheHome)
        (\_ -> restore original)
        (\_ -> Import.loadRelativeTo directory Import.UseSemanticCache parsed)
  where
    restore Nothing = unsetEnv "XDG_CACHE_HOME"
    restore (Just value) = setEnv "XDG_CACHE_HOME" value

semanticCacheFile :: Text.Text -> IO FilePath
semanticCacheFile hashCode = do
    cacheHome <- lookupEnv "XDG_CACHE_HOME"
    case cacheHome of
        Nothing ->
            fail "XDG_CACHE_HOME is unset"
        Just home ->
            pure (home </> "dhall" </> ("1220" <> Text.unpack (Text.drop 7 hashCode)))

withFreshCacheHome :: IO a -> IO a
withFreshCacheHome action = do
    original <- lookupEnv "XDG_CACHE_HOME"
    Temp.withSystemTempDirectory "dhall-frozen-import" $ \cacheDir ->
        bracket
            (setEnv "XDG_CACHE_HOME" cacheDir)
            (\_ -> restore original)
            (\_ -> action)
  where
    restore Nothing = unsetEnv "XDG_CACHE_HOME"
    restore (Just value) = setEnv "XDG_CACHE_HOME" value
