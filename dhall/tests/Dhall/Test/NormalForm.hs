{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Byte-for-byte checks for fused normal-form CBOR encoding, plus the
-- frozen-import cache path that consumes those bytes.
module Dhall.Test.NormalForm where

import Control.Exception (SomeException, bracket, try)
import Control.Monad.Trans.State.Strict (runStateT)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as ByteString.Lazy
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import qualified Data.Void as Void
import qualified Dhall.Binary as Binary
import qualified Dhall.Core as Core
import qualified Dhall.Import as Import
import Dhall.Map ()
import qualified Dhall.Parser as Parser
import qualified System.Directory as Directory
import qualified System.Environment as Environment
import qualified System.FilePath as FilePath
import qualified System.IO.Temp as Temp
import qualified Test.Tasty as Tasty

getTests :: IO TestTree
getTests = return
    (Tasty.testGroup "Fused normal-form CBOR"
        [ testCase "Fused encoding matches normalize, alpha-normalize, encode"
            fusedEncodingMatchesReferenceTest
        , testCase "Hashed library miss writes the reference cache bytes"
            hashedLibraryMissWritesReferenceBytesTest
        , testCase "Changing only the unused field rejects the original hash"
            unusedFieldChangeRejectsHashTest
        , testCase "Keep-source path rejects a change to the unused field"
            unusedFieldChangeRejectsHashKeepSourceTest
        , testCase "Shared hashed miss keeps the resolved source"
            sharedHashedMissKeepsSourceTest
        , testCase "Default loadWithShared still inlines the hashed normal form"
            defaultSharedLoadStillNormalizesTest
        , testCase "Public load still inlines the hashed normal form"
            publicLoadStillNormalizesTest
        , testCase "Nested hashed imports keep source and still evaluate"
            nestedHashedKeepSourceTest
        , testCase "Reused Status reuses a verified source import"
            reusedStatusKeepsVerifiedSourceTest
        , testCase "Cache-write failure still returns a usable verified import"
            cacheWriteFailureStillUsableTest
        , testCase "Parent cache key matches on a cold miss and a warm hit"
            parentKeyMatchesColdAndWarmTest
        ])

referenceBytes :: Core.Expr s Void.Void -> ByteString.Lazy.ByteString
referenceBytes expression =
    Binary.encodeExpression
        (Core.alphaNormalize (Core.normalize expression) :: Core.Expr Void.Void Void.Void)

fusedEncodingMatchesReferenceTest :: IO ()
fusedEncodingMatchesReferenceTest =
    mapM_ checkCase cases
  where
    checkCase (name, source) = do
        expression <- parse source
        resolved <- Import.assertNoImports expression
        let denoted = Core.denote resolved :: Core.Expr Void.Void Void.Void
        assertEqual
            name
            (referenceBytes denoted)
            (Binary.encodeNormalForm denoted)

    cases =
        [ ("identity", "λ(x : Bool) → x")
        , ("shadowed binders", "λ(x : Bool) → λ(x : Bool) → x")
        , ("nested shadowing", "λ(x : Natural) → λ(y : Natural) → λ(x : Natural) → x + y")
        , ("partial Natural/subtract", "Natural/subtract 0")
        , ("partial Text/replace", "Text/replace \"\"")
        , ("record order", "{ b = 1, a = True }")
        , ("union alternative", "< Left : Natural | Right : Bool >.Left 1")
        , ("empty list", "[] : List Natural")
        , ("non-empty list", "[1, 2, 3]")
        , ("optional", "Some 1")
        , ("interpolated text", "\"a${Natural/show 1}b\"")
        , ("double", "1.5")
        , ("negative zero", "-0.0")
        , ("date", "2020-01-02")
        , ("time", "03:04:05.006")
        , ("timezone", "+01:30")
        , ("large2-style expansion", largeExpansion)
        ]

    largeExpansion =
        Text.unlines
            [ "let n = 3"
            , "let h = λ(x : Natural) → λ(b : Bool) → if b then x else x + 1"
            , "let k ="
            , "      λ(x : Natural) →"
            , "        if Natural/isZero x"
            , "        then h x (Natural/isZero x)"
            , "        else h (x + 1) (Natural/isZero x)"
            , "in λ(p : Natural) → Natural/fold n Natural k p"
            ]

hashedLibraryMissWritesReferenceBytesTest :: IO ()
hashedLibraryMissWritesReferenceBytesTest = withTempCache $ \cacheDir ->
    Temp.withSystemTempDirectory "dhall-fused-lib" $ \dir -> do
        Text.IO.writeFile (dir FilePath.</> "library.dhall") librarySource
        let libraryPath = dir FilePath.</> "library.dhall"
        parsedLibrary <- parseFile libraryPath
        resolvedLibrary <-
            Import.loadRelativeTo dir Import.IgnoreSemanticCache parsedLibrary
        let denoted = Core.denote resolvedLibrary :: Core.Expr Void.Void Void.Void
            expectedBytes = referenceBytes denoted
            hashCode = Import.hashExpressionToCode
                (Core.alphaNormalize (Core.normalize denoted))
            caller = "./library.dhall " <> hashCode <> "\n"
        parsedCaller <- Core.throws (Parser.exprFromText libraryPath caller)
        _ <- Import.loadRelativeTo dir Import.UseSemanticCache parsedCaller

        let cacheFile =
                cacheDir
                    FilePath.</> "dhall"
                    FilePath.</> ("1220" <> Text.unpack (Text.drop 7 hashCode))
        exists <- Directory.doesFileExist cacheFile
        assertBool "semantic cache file should exist after a verified miss" exists
        cached <- ByteString.readFile cacheFile
        assertEqual
            "cache bytes should match the reference encoding"
            expectedBytes
            (ByteString.Lazy.fromStrict cached)

        decoded <- case Binary.decodeExpression (ByteString.Lazy.fromStrict cached) of
            Left err ->
                assertFailure ("failed to decode cache product: " <> show err)
            Right expression ->
                return (expression :: Core.Expr Void.Void Void.Void)
        warmed <- Import.loadRelativeTo dir Import.UseSemanticCache parsedCaller
        assertEqual
            "warm load should decode the cached normal form"
            decoded
            (Core.denote warmed)

sharedHashedMissKeepsSourceTest :: IO ()
sharedHashedMissKeepsSourceTest = withTempCache $ \cacheDir ->
    Temp.withSystemTempDirectory "dhall-fused-shared" $ \dir -> do
        Text.IO.writeFile (dir FilePath.</> "library.dhall") librarySource
        let libraryPath = dir FilePath.</> "library.dhall"
        parsedLibrary <- parseFile libraryPath
        resolvedLibrary <-
            Import.loadRelativeTo dir Import.IgnoreSemanticCache parsedLibrary
        let hashCode =
                Import.hashExpressionToCode
                    ( Core.alphaNormalize
                        (Core.normalize (Core.denote resolvedLibrary))
                    )
            caller =
                "let lib = ./library.dhall "
                    <> hashCode
                    <> " in lib.g (lib.h 123) (lib.h 456)\n"
        parsedCaller <- Core.throws (Parser.exprFromText libraryPath caller)
        ((resolved, shared), status) <-
            runStateT
                (Import.loadWithShared parsedCaller)
                (keepSourceStatus dir)
        let denoted = Core.denote resolved :: Core.Expr Void.Void Void.Void
            nf = Core.normalize denoted
        assertBool
            "shared hashed miss should keep the unresolved library source"
            (denoted /= nf)
        let evaluated =
                Core.normalize
                    (Import.normalizeLoaded status shared)
                    :: Core.Expr Void.Void Void.Void
        assertEqual
            "caller result should stay the small normal form"
            (Core.NaturalLit 581)
            evaluated

        let cacheFile =
                cacheDir
                    FilePath.</> "dhall"
                    FilePath.</> ("1220" <> Text.unpack (Text.drop 7 hashCode))
        cached <- ByteString.readFile cacheFile
        assertEqual
            "shared miss should still write the reference cache bytes"
            (referenceBytes (Core.denote resolvedLibrary))
            (ByteString.Lazy.fromStrict cached)

unusedFieldChangeRejectsHashTest :: IO ()
unusedFieldChangeRejectsHashTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-fused-unused" $ \dir -> do
        let libraryPath = dir FilePath.</> "library.dhall"
        Text.IO.writeFile libraryPath librarySource
        parsedLibrary <- parseFile libraryPath
        resolvedLibrary <-
            Import.loadRelativeTo dir Import.IgnoreSemanticCache parsedLibrary
        let hashCode =
                Import.hashExpressionToCode
                    ( Core.alphaNormalize
                        (Core.normalize (Core.denote resolvedLibrary))
                    )
        Text.IO.writeFile libraryPath changedLibrarySource
        let caller =
                "let lib = ./library.dhall "
                    <> hashCode
                    <> " in lib.g (lib.h 123) (lib.h 456)\n"
        parsedCaller <- Core.throws (Parser.exprFromText libraryPath caller)
        result <- try (Import.loadRelativeTo dir Import.UseSemanticCache parsedCaller)
        case result of
            Left (_e :: SomeException) ->
                return ()
            Right loaded ->
                assertFailure
                    ( "changed unused field should fail the original hash, got "
                        <> show (Core.denote loaded :: Core.Expr Void.Void Void.Void)
                    )

unusedFieldChangeRejectsHashKeepSourceTest :: IO ()
unusedFieldChangeRejectsHashKeepSourceTest = withTempCache $ \cacheDir ->
    Temp.withSystemTempDirectory "dhall-fused-unused-shared" $ \dir -> do
        let libraryPath = dir FilePath.</> "library.dhall"
        Text.IO.writeFile libraryPath librarySource
        parsedLibrary <- parseFile libraryPath
        resolvedLibrary <-
            Import.loadRelativeTo dir Import.IgnoreSemanticCache parsedLibrary
        let hashCode =
                Import.hashExpressionToCode
                    ( Core.alphaNormalize
                        (Core.normalize (Core.denote resolvedLibrary))
                    )
        Text.IO.writeFile libraryPath changedLibrarySource
        let caller =
                "let lib = ./library.dhall "
                    <> hashCode
                    <> " in lib.g (lib.h 123) (lib.h 456)\n"
        parsedCaller <- Core.throws (Parser.exprFromText libraryPath caller)
        result <-
            try
                ( runStateT
                    (Import.loadWithShared parsedCaller)
                    (keepSourceStatus dir)
                )
        case result of
            Left (_e :: SomeException) -> do
                let cacheFile =
                        cacheDir
                            FilePath.</> "dhall"
                            FilePath.</> ("1220" <> Text.unpack (Text.drop 7 hashCode))
                exists <- Directory.doesFileExist cacheFile
                assertBool
                    "failed unused-field hash should not publish a cache entry"
                    (not exists)
            Right ((resolved, _), _) ->
                assertFailure
                    ( "changed unused field should fail the original hash, got "
                        <> show (Core.denote resolved :: Core.Expr Void.Void Void.Void)
                    )

reducibleSource :: Text.Text
reducibleSource = "let x = 1 + 1 in x"

keepSourceStatus :: FilePath -> Import.Status
keepSourceStatus dir =
    (Import.emptyStatus dir) { Import._keepVerifiedSource = True }

librarySource :: Text.Text
librarySource =
    "let g = λ(x : Natural) → λ(y : Natural) → x + y\n\
    \let h = λ(x : Natural) → x + 1\n\
    \let f = λ(p : Natural) → Natural/fold 3 Natural (λ(x : Natural) → x + 1) p\n\
    \in { f, g, h }\n"

changedLibrarySource :: Text.Text
changedLibrarySource =
    "let g = λ(x : Natural) → λ(y : Natural) → x + y\n\
    \let h = λ(x : Natural) → x + 1\n\
    \let f = λ(p : Natural) → Natural/fold 3 Natural (λ(x : Natural) → x + 2) p\n\
    \in { f, g, h }\n"

defaultSharedLoadStillNormalizesTest :: IO ()
defaultSharedLoadStillNormalizesTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-fused-default-shared" $ \dir -> do
        Text.IO.writeFile (dir FilePath.</> "library.dhall") reducibleSource
        parsedLibrary <- parseFile (dir FilePath.</> "library.dhall")
        resolvedLibrary <-
            Import.loadRelativeTo dir Import.IgnoreSemanticCache parsedLibrary
        let hashCode =
                Import.hashExpressionToCode
                    ( Core.alphaNormalize
                        (Core.normalize (Core.denote resolvedLibrary))
                    )
            caller = "./library.dhall " <> hashCode <> "\n"
        parsedCaller <-
            Core.throws (Parser.exprFromText (dir FilePath.</> "library.dhall") caller)
        (resolved, _) <-
            fmap fst $
                runStateT
                    (Import.loadWithShared parsedCaller)
                    (Import.emptyStatus dir)
        assertEqual
            "default loadWithShared should inline the hashed normal form"
            (Core.NaturalLit 2 :: Core.Expr Void.Void Void.Void)
            (Core.alphaNormalize (Core.denote resolved))

publicLoadStillNormalizesTest :: IO ()
publicLoadStillNormalizesTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-fused-public-load" $ \dir -> do
        Text.IO.writeFile (dir FilePath.</> "library.dhall") reducibleSource
        parsedLibrary <- parseFile (dir FilePath.</> "library.dhall")
        resolvedLibrary <-
            Import.loadRelativeTo dir Import.IgnoreSemanticCache parsedLibrary
        let hashCode =
                Import.hashExpressionToCode
                    ( Core.alphaNormalize
                        (Core.normalize (Core.denote resolvedLibrary))
                    )
            caller = "./library.dhall " <> hashCode <> "\n"
        parsedCaller <-
            Core.throws (Parser.exprFromText (dir FilePath.</> "library.dhall") caller)
        loaded <- Import.loadRelativeTo dir Import.UseSemanticCache parsedCaller
        assertEqual
            "public load should inline the hashed normal form"
            (Core.NaturalLit 2 :: Core.Expr Void.Void Void.Void)
            (Core.alphaNormalize (Core.denote loaded))

nestedHashedKeepSourceTest :: IO ()
nestedHashedKeepSourceTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-fused-nested" $ \dir -> do
        Text.IO.writeFile (dir FilePath.</> "child.dhall") reducibleSource
        parsedChild <- parseFile (dir FilePath.</> "child.dhall")
        resolvedChild <- Import.assertNoImports parsedChild
        let childHash =
                Import.hashExpressionToCode
                    ( Core.alphaNormalize
                        (Core.normalize (Core.denote resolvedChild))
                    )
            parentHash =
                Import.hashExpressionToCode
                    (Core.alphaNormalize (Core.NaturalLit 2))
        Text.IO.writeFile
            (dir FilePath.</> "parent.dhall")
            ("./child.dhall " <> childHash <> "\n")
        let caller = "./parent.dhall " <> parentHash <> "\n"
        parsedCaller <-
            Core.throws (Parser.exprFromText (dir FilePath.</> "parent.dhall") caller)
        ((resolved, shared), status) <-
            runStateT
                (Import.loadWithShared parsedCaller)
                (keepSourceStatus dir)
        let denoted = Core.denote resolved :: Core.Expr Void.Void Void.Void
        assertBool
            "nested hashed miss should keep the unresolved parent source"
            (denoted /= Core.normalize denoted)
        assertEqual
            "nested hashed caller should still evaluate to 2"
            (Core.NaturalLit 2)
            ( Core.normalize (Import.normalizeLoaded status shared)
                :: Core.Expr Void.Void Void.Void
            )

reusedStatusKeepsVerifiedSourceTest :: IO ()
reusedStatusKeepsVerifiedSourceTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-fused-reuse" $ \dir -> do
        Text.IO.writeFile (dir FilePath.</> "library.dhall") librarySource
        parsedLibrary <- parseFile (dir FilePath.</> "library.dhall")
        resolvedLibrary <-
            Import.loadRelativeTo dir Import.IgnoreSemanticCache parsedLibrary
        let hashCode =
                Import.hashExpressionToCode
                    ( Core.alphaNormalize
                        (Core.normalize (Core.denote resolvedLibrary))
                    )
            caller =
                "let lib = ./library.dhall "
                    <> hashCode
                    <> " in lib.g (lib.h 123) (lib.h 456)\n"
        parsedCaller <-
            Core.throws (Parser.exprFromText (dir FilePath.</> "library.dhall") caller)
        ((_, shared1), status1) <-
            runStateT
                (Import.loadWithShared parsedCaller)
                (keepSourceStatus dir)
        ((resolved2, shared2), status2) <-
            runStateT (Import.loadWithShared parsedCaller) status1
        assertEqual
            "first evaluation"
            (Core.NaturalLit 581)
            ( Core.normalize (Import.normalizeLoaded status1 shared1)
                :: Core.Expr Void.Void Void.Void
            )
        assertEqual
            "reused Status should evaluate to the same result"
            (Core.NaturalLit 581)
            ( Core.normalize (Import.normalizeLoaded status2 shared2)
                :: Core.Expr Void.Void Void.Void
            )
        assertBool
            "reused Status should still keep the resolved source"
            ( (Core.denote resolved2 :: Core.Expr Void.Void Void.Void)
                /= Core.normalize (Core.denote resolved2)
            )

cacheWriteFailureStillUsableTest :: IO ()
cacheWriteFailureStillUsableTest =
    Temp.withSystemTempDirectory "dhall-fused-unwritable" $ \cacheDir ->
        Temp.withSystemTempDirectory "dhall-fused-unwritable-src" $ \dir -> do
            originalCache <- Environment.lookupEnv "XDG_CACHE_HOME"
            let restoreCache =
                    maybe
                        (Environment.unsetEnv "XDG_CACHE_HOME")
                        (Environment.setEnv "XDG_CACHE_HOME")
                        originalCache
            bracket
                (Environment.setEnv "XDG_CACHE_HOME" cacheDir)
                (const restoreCache)
                $ \_ -> do
                    Directory.createDirectoryIfMissing
                        True
                        (cacheDir FilePath.</> "dhall")
                    Directory.setPermissions
                        (cacheDir FilePath.</> "dhall")
                        ( Directory.emptyPermissions
                            { Directory.readable = True
                            , Directory.searchable = True
                            }
                        )
                    Text.IO.writeFile (dir FilePath.</> "library.dhall") librarySource
                    parsedLibrary <- parseFile (dir FilePath.</> "library.dhall")
                    resolvedLibrary <-
                        Import.loadRelativeTo
                            dir
                            Import.IgnoreSemanticCache
                            parsedLibrary
                    let hashCode =
                            Import.hashExpressionToCode
                                ( Core.alphaNormalize
                                    (Core.normalize (Core.denote resolvedLibrary))
                                )
                        caller =
                            "let lib = ./library.dhall "
                                <> hashCode
                                <> " in lib.g (lib.h 123) (lib.h 456)\n"
                    parsedCaller <-
                        Core.throws
                            (Parser.exprFromText (dir FilePath.</> "library.dhall") caller)
                    ((_, shared), status) <-
                        runStateT
                            (Import.loadWithShared parsedCaller)
                            ( (keepSourceStatus dir)
                                { Import._reportWarning = \_ -> pure () }
                            )
                    Directory.setPermissions
                        (cacheDir FilePath.</> "dhall")
                        ( Directory.emptyPermissions
                            { Directory.readable = True
                            , Directory.writable = True
                            , Directory.searchable = True
                            }
                        )
                    assertEqual
                        "verified import should still evaluate after a cache-write failure"
                        (Core.NaturalLit 581)
                        ( Core.normalize (Import.normalizeLoaded status shared)
                            :: Core.Expr Void.Void Void.Void
                        )

parentKeyMatchesColdAndWarmTest :: IO ()
parentKeyMatchesColdAndWarmTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-fused-parent-key" $ \dir -> do
        Text.IO.writeFile (dir FilePath.</> "child.dhall") reducibleSource
        parsedChild <- parseFile (dir FilePath.</> "child.dhall")
        resolvedChild <- Import.assertNoImports parsedChild
        let childHash =
                Import.hashExpressionToCode
                    ( Core.alphaNormalize
                        (Core.normalize (Core.denote resolvedChild))
                    )
        Text.IO.writeFile
            (dir FilePath.</> "parent.dhall")
            ("./child.dhall " <> childHash <> "\n")
        parsedParent <- parseFile (dir FilePath.</> "parent.dhall")
        (_, coldStatus) <-
            runStateT
                (Import.loadWithShared parsedParent)
                (keepSourceStatus dir)
        (_, warmStatus) <-
            runStateT
                (Import.loadWithShared parsedParent)
                (keepSourceStatus dir)
        assertBool
            "cold miss should record a parent cache key"
            (Import._merkleHashCache coldStatus /= mempty)
        assertBool
            "warm hit should reuse the same parent cache key"
            ( Import._merkleHashCache coldStatus
                == Import._merkleHashCache warmStatus
            )

parse :: Text.Text -> IO (Core.Expr Parser.Src Core.Import)
parse = Core.throws . Parser.exprFromText "(test)"

parseFile :: FilePath -> IO (Core.Expr Parser.Src Core.Import)
parseFile path = do
    text <- Text.IO.readFile path
    Core.throws (Parser.exprFromText path text)

withTempCache :: (FilePath -> IO a) -> IO a
withTempCache action =
    Temp.withSystemTempDirectory "dhall-fused-nf" $ \cacheDir -> do
        originalCache <- Environment.lookupEnv "XDG_CACHE_HOME"
        let setCache = Environment.setEnv "XDG_CACHE_HOME" cacheDir
            restoreCache =
                maybe
                    (Environment.unsetEnv "XDG_CACHE_HOME")
                    (Environment.setEnv "XDG_CACHE_HOME")
                    originalCache
        bracket setCache (const restoreCache) (\_ -> action cacheDir)
