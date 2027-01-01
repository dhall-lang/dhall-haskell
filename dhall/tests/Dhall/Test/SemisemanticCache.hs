{-# LANGUAGE OverloadedStrings #-}

-- | Unit tests for the disk cache used by Code imports without integrity
-- checks (@$XDG_CACHE_HOME/dhall-haskell-v2/@).
--
-- Imports still typecheck in memory. The on-disk entry for a new Code import
-- is tag 3 plus the CBOR encoding of the inferred type. Tag 1 is an older
-- "already type-checked" marker with no type; the loader still accepts it.
module Dhall.Test.SemisemanticCache where

import Control.Exception            (SomeException, bracket, try)
import Control.Monad                (void)
import Data.Foldable                (traverse_)
import Data.List                    (sort, (\\))
import Data.IORef                   (modifyIORef', newIORef, readIORef)
import Data.Void                    (Void)
import Dhall.Src                    (Src)
import System.FilePath              (takeDirectory, takeFileName, (</>))
import Test.Tasty                   (TestTree)
import Test.Tasty.HUnit             (assertBool, assertEqual, assertFailure, testCase)

import qualified Control.Monad.Trans.State.Strict as State
import qualified Data.ByteString    as ByteString
import qualified Data.Text          as Text
import qualified Data.Text.IO       as Text.IO
import qualified Dhall
import qualified Dhall.Context      as Context
import qualified Dhall.Core         as Core
import qualified Dhall.Import       as Import
import qualified Dhall.Map          as Map
import qualified Dhall.Parser       as Parser
import qualified Dhall.TypeCheck    as TypeCheck
import qualified Lens.Micro
import qualified System.Directory   as Directory
import qualified System.Environment as Environment
import qualified System.IO.Temp     as Temp
import qualified Test.Tasty         as Tasty

getTests :: IO TestTree
getTests = return
    (Tasty.testGroup "Semisemantic cache"
        [ testCase "Typechecked type is cached and reused" typecheckedMarkerCachedTest
        , testCase "Large import stores its type only" largeNFMarkerTest
        , testCase "Child type change invalidates parent cache" childChangeInvalidatesParentTest
        , testCase "as Text to as Bytes mode edit refreshes parent type" rawModeEditRefreshesParentTypeTest
        , testCase "Shadowed starting context is part of the cache key" shadowedContextCacheKeyTest
        , testCase "Reordered dependent substitutions are part of the cache key" reorderedSubstitutionsCacheKeyTest
        , testCase "Unused alternative inside an imported file is not keyed" unusedAlternativeInsideImportTest
        , testCase "Selected ? arm is part of the cache key" selectedAlternativeCacheKeyTest
        , testCase "Unverified frozen child uses the loaded product identity" unverifiedFrozenChildParentTypeTest
        , testCase "Cache I/O failure does not fail the import" cacheIOFailureIsMissTest
        , testCase "First cache-directory failure warns" cacheDirectoryWarningTest
        , testCase "Legacy tag-1 marker upgrades to a stored type" tag1MarkerUpgradeTest
        , testCase "Raw wrapper stores its inferred type" rawWrapperStoresTypeTest
        , testCase "Tag-1 hit that cannot recover a type is not rewritten" tag1NoRewriteWhenUpgradeGivesUpTest
        , testCase "Unknown semisemantic tag is a miss" unknownTagIsMissTest
        , testCase "Invalid tag-3 type body is recovered" invalidTag3BodyRecoveryTest
        , testCase "Frozen child keeps the parent cache key across a semantic-cache hit" frozenChildParentCacheKeyStableTest
        , testCase "Unused remote arm is not chained under --no-remote" unusedAlternativeRejectRemoteTest
        , testCase "Unnoted unused alternative is not chained" unnotedUnusedAlternativeTest
        , testCase "Reused Status refreshes types after the starting context changes" reusedStatusContextChangeTest
        , testCase "Reused Status refreshes values after substitutions change" reusedStatusSubstitutionChangeTest
        , testCase "Unnoted root alternative survives substitutions" unnotedSubstitutedAlternativeTest
        , testCase "Identical unnoted alternatives keep distinct arms" identicalUnnotedAlternativesTest
        , testCase "Missing arm records decline compositional checking" missingArmRecordDeclinesCheckTest
        , testCase "Lens substitution change clears leftover import sources" reusedStatusClearsImportSourcesTest
        , testCase "Unverified semantic-cache hit and miss keep the parent type" unverifiedHitAndMissParentTypeTest
        , testCase "Reused Status with verification off follows a hashed child source change" reusedStatusUnverifiedHashedChildTest
        , testCase "Lens semantic-cache mode change clears loaded products" reusedStatusSemanticCacheModeTest
        , testCase "loadWithStatus mode change drops a reused Status cache" loadWithStatusClearsReusedCacheTest
        , testCase "Shared dummy source spans keep distinct ? arms" sharedDummySrcAlternativesTest
        , testCase "Unused remote under let, list, and merge is not chained" unusedAlternativeUnderLetListMergeTest
        , testCase "Unnoted unused remote under let, list, and merge is not chained" unnotedUnusedAlternativeUnderLetListMergeTest
        , testCase "Missing loaded-product edge does not reuse a declared hash" missingEdgeHashDoesNotReuseDeclaredHashTest
        , testCase "Unknown ? arm names the child by the loaded product" unknownArmUsesLoadedProductEdgeTest
        , testCase "Missing edge hash follows the cached child product" missingEdgeHashFollowsCachedProductTest
        , testCase "Starting-context lens drops stored merkle edges" startingContextLensDropsMerkleEdgesTest
        , testCase "No-alternative import still caches and reloads" noAlternativeImportCachesTest
        , testCase "Cached alternative import keeps the loaded arm" cachedAlternativeKeepsLoadedArmTest
        ])

withTempCache :: (FilePath -> IO a) -> IO a
withTempCache action =
    Temp.withSystemTempDirectory "dhall-semisemantic" $ \cacheDir -> do
        originalCache <- Environment.lookupEnv "XDG_CACHE_HOME"

        let setCache = Environment.setEnv "XDG_CACHE_HOME" cacheDir

        let restoreCache =
                maybe
                    (Environment.unsetEnv "XDG_CACHE_HOME")
                    (Environment.setEnv "XDG_CACHE_HOME")
                    originalCache

        bracket setCache (const restoreCache) (\_ -> action cacheDir)

-- Same directory name as 'Import' uses under @$XDG_CACHE_HOME@.
semisemanticCacheDir :: FilePath -> FilePath
semisemanticCacheDir cacheDir = cacheDir </> "dhall-haskell-v2"

listCacheFiles :: FilePath -> IO [FilePath]
listCacheFiles cacheDir = do
    let dir = semisemanticCacheDir cacheDir
    exists <- Directory.doesDirectoryExist dir
    if exists
        then fmap (map (dir </>)) (Directory.listDirectory dir)
        else return []

-- | Load a Dhall file without putting its filesystem path in the expression.
-- Windows absolute paths such as @C:/Users/...@ are not valid Dhall syntax
-- (the parser reads @C:@ as a label plus annotation).
inputFile :: FilePath -> IO (Core.Expr Src Void)
inputFile path = do
    let settings =
            Lens.Micro.set Dhall.rootDirectory (takeDirectory path)
                Dhall.defaultInputSettings
        importExpr = "./" <> Text.pack (takeFileName path)
    Dhall.inputExprWithSettings settings importExpr

inputFileWithSettings
    :: FilePath -> Dhall.InputSettings -> IO (Core.Expr Src Void)
inputFileWithSettings path settings = do
    let settings' =
            Lens.Micro.set Dhall.rootDirectory (takeDirectory path) settings
        importExpr = "./" <> Text.pack (takeFileName path)
    Dhall.inputExprWithSettings settings' importExpr

assertNormalizedEqual
    :: String -> Core.Expr Src Void -> Core.Expr Src Void -> IO ()
assertNormalizedEqual message expected actual =
    assertEqual
        message
        (Core.normalize (Core.denote expected) :: Core.Expr Void Void)
        (Core.normalize (Core.denote actual) :: Core.Expr Void Void)

inferredType :: Core.Expr Src Void -> IO (Core.Expr Src Void)
inferredType expr =
    case TypeCheck.typeOf expr of
        Left err ->
            assertFailure ("type inference failed: " <> show err)
        Right typ ->
            return typ

inferredTypeWith
    :: Context.Context (Core.Expr Src Void)
    -> Core.Expr Src Void
    -> IO (Core.Expr Src Void)
inferredTypeWith ctx expr =
    case TypeCheck.typeWith ctx expr of
        Left err ->
            assertFailure ("type inference failed: " <> show err)
        Right typ ->
            return typ

overwriteCachePayloads :: FilePath -> ByteString.ByteString -> IO [FilePath]
overwriteCachePayloads cacheDir payload = do
    files <- listCacheFiles cacheDir
    assertBool "expected a semisemantic cache entry to overwrite" (not (null files))
    traverse_ (`ByteString.writeFile` payload) files
    return files

-- | Code imports store the inferred type (tag byte 3); normalization is delayed
--   until the whole resolved expression is evaluated.
typecheckedMarkerCachedTest :: IO ()
typecheckedMarkerCachedTest = withTempCache $ \cacheDir -> do
    tempFile <- Temp.writeTempFile "." "small.dhall" "1 + 1"

    void (inputFile tempFile)
    filesAfterFirst <- listCacheFiles cacheDir
    assertBool
        "first load should write a semisemantic cache entry"
        (not (null filesAfterFirst))

    traverse_ checkTypedTag filesAfterFirst

    result1 <- inputFile tempFile
    result2 <- inputFile tempFile
    assertNormalizedEqual "cached reload should match" result1 result2
    typ1 <- inferredType result1
    typ2 <- inferredType result2
    assertEqual "cached reload should keep the inferred type" typ1 typ2

    Directory.removeFile tempFile
  where
    checkTypedTag file = do
        bytes <- ByteString.readFile file
        assertEqual
            ("Code imports should store the inferred type in " <> file)
            3
            (ByteString.head bytes)
        assertBool
            ("type payload should not be empty in " <> file)
            (ByteString.length bytes > 1)

-- | Large Text payload: store the inferred type (tag byte 3), not the text.
largeNFMarkerTest :: IO ()
largeNFMarkerTest = withTempCache $ \cacheDir -> do
    let big = Text.replicate 70000 "a"
    tempFile <-
        Temp.writeTempFile "." "large.dhall" (Text.unpack ("\"" <> big <> "\""))

    result1 <- inputFile tempFile
    files <- listCacheFiles cacheDir
    assertBool "large import should write a cache entry" (not (null files))

    traverse_
        (\file -> do
            bytes <- ByteString.readFile file
            assertEqual
                ("large import should store its type in " <> file)
                3
                (ByteString.head bytes)
            size <- Directory.getFileSize file
            assertBool "type file must stay tiny" (size < 32)
        )
        files

    result2 <- inputFile tempFile
    assertNormalizedEqual "marker hit should still evaluate" result1 result2

    Directory.removeFile tempFile

-- | Changing a child's type must not reuse a stale parent cache entry.
--   Evaluation alone can pass even if the cached type is stale, because
--   source is fetched before the type lookup.
childChangeInvalidatesParentTest :: IO ()
childChangeInvalidatesParentTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-invalidate" $ \dir -> do
        let childPath = dir </> "child.dhall"
        let parentPath = dir </> "parent.dhall"

        Text.IO.writeFile childPath "1"
        Text.IO.writeFile parentPath "{ n = ./child.dhall }"

        result1 <- inputFile parentPath
        expected1 <- Dhall.inputExpr "{ n = 1 }"
        assertNormalizedEqual "initial child value" expected1 result1
        typ1 <- inferredType result1
        expectedTyp1 <- Dhall.inputExpr "{ n : Natural }"
        assertEqual "initial parent type" expectedTyp1 typ1

        Text.IO.writeFile childPath "\"hello\""

        result2 <- inputFile parentPath
        expected2 <- Dhall.inputExpr "{ n = \"hello\" }"
        assertNormalizedEqual
            "parent must observe child type change (merkle miss)"
            expected2
            result2
        typ2 <- inferredType result2
        expectedTyp2 <- Dhall.inputExpr "{ n : Text }"
        assertEqual
            "parent type must follow the child's new type"
            expectedTyp2
            typ2

-- | A mode-only edit from @as Text@ to @as Bytes@ changes the child's type.
--   The parent cache key must include that mode.
rawModeEditRefreshesParentTypeTest :: IO ()
rawModeEditRefreshesParentTypeTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-raw-mode" $ \dir -> do
        let rawPath = dir </> "payload.bin"
        let parentPath = dir </> "parent.dhall"

        ByteString.writeFile rawPath "abc"
        Text.IO.writeFile parentPath "{ x = ./payload.bin as Text }"

        coldText <- inputFile parentPath
        warmText <- inputFile parentPath
        typColdText <- inferredType coldText
        typWarmText <- inferredType warmText
        expectedTextTyp <- Dhall.inputExpr "{ x : Text }"
        assertEqual "cold as Text parent type" expectedTextTyp typColdText
        assertEqual "warm as Text parent type" expectedTextTyp typWarmText
        assertNormalizedEqual "warm as Text value" coldText warmText

        Text.IO.writeFile parentPath "{ x = ./payload.bin as Bytes }"

        coldBytes <- inputFile parentPath
        warmBytes <- inputFile parentPath
        typColdBytes <- inferredType coldBytes
        typWarmBytes <- inferredType warmBytes
        expectedBytesTyp <- Dhall.inputExpr "{ x : Bytes }"
        assertEqual "cold as Bytes parent type" expectedBytesTyp typColdBytes
        assertEqual
            "warm as Bytes parent type must not reuse the as Text type"
            expectedBytesTyp
            typWarmBytes
        assertNormalizedEqual "warm as Bytes value" coldBytes warmBytes

-- | A starting context may bind the same name twice. The cache key must keep
--   the nearest binding.
shadowedContextCacheKeyTest :: IO ()
shadowedContextCacheKeyTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-shadow-ctx" $ \dir -> do
        let path = dir </> "uses-x.dhall"
        Text.IO.writeFile path "x"

        let shadowed =
                Context.insert "x" Core.Text
                    (Context.insert "x" Core.Natural Context.empty)
            naturalOnly =
                Context.insert "x" Core.Natural Context.empty
            settings ctx =
                Lens.Micro.set Dhall.startingContext ctx Dhall.defaultInputSettings

        shadowedCold <- inputFileWithSettings path (settings shadowed)
        shadowedWarm <- inputFileWithSettings path (settings shadowed)
        typShadowedCold <- inferredTypeWith shadowed shadowedCold
        typShadowedWarm <- inferredTypeWith shadowed shadowedWarm
        assertEqual "shadowed context cold type" Core.Text typShadowedCold
        assertEqual "shadowed context warm type" Core.Text typShadowedWarm

        naturalCold <- inputFileWithSettings path (settings naturalOnly)
        naturalWarm <- inputFileWithSettings path (settings naturalOnly)
        typNaturalCold <- inferredTypeWith naturalOnly naturalCold
        typNaturalWarm <- inferredTypeWith naturalOnly naturalWarm
        assertEqual "unshadowed context cold type" Core.Natural typNaturalCold
        assertEqual
            "unshadowed context must not reuse the shadowed type"
            Core.Natural
            typNaturalWarm
        assertNormalizedEqual "unshadowed warm value" naturalCold naturalWarm

-- | Dependent substitutions chain in insertion order. Two maps with the same
--   keys and values can infer different types, so the key must keep that order.
reorderedSubstitutionsCacheKeyTest :: IO ()
reorderedSubstitutionsCacheKeyTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-subst-order" $ \dir -> do
        let path = dir </> "uses-foo.dhall"
        Text.IO.writeFile path "Foo"

        let ctx = Context.insert "Bar" Core.Text Context.empty
            forward =
                Map.fromList
                    [ ("Foo", Core.Var "Bar")
                    , ("Bar", Core.NaturalLit 1)
                    ]
            backward =
                Map.fromList
                    [ ("Bar", Core.NaturalLit 1)
                    , ("Foo", Core.Var "Bar")
                    ]
            settings subst =
                  Lens.Micro.set Dhall.startingContext ctx
                . Lens.Micro.set Dhall.substitutions subst
                $ Dhall.defaultInputSettings

        forwardCold <- inputFileWithSettings path (settings forward)
        forwardWarm <- inputFileWithSettings path (settings forward)
        typForwardCold <- inferredTypeWith ctx forwardCold
        typForwardWarm <- inferredTypeWith ctx forwardWarm
        assertEqual "forward substitution cold type" Core.Natural typForwardCold
        assertEqual "forward substitution warm type" Core.Natural typForwardWarm
        assertNormalizedEqual
            "forward substitution value"
            (Core.NaturalLit 1)
            forwardCold

        backwardCold <- inputFileWithSettings path (settings backward)
        backwardWarm <- inputFileWithSettings path (settings backward)
        typBackwardCold <- inferredTypeWith ctx backwardCold
        typBackwardWarm <- inferredTypeWith ctx backwardWarm
        assertEqual "backward substitution cold type" Core.Text typBackwardCold
        assertEqual
            "backward substitution must not reuse the forward type"
            Core.Text
            typBackwardWarm
        assertNormalizedEqual "backward substitution warm value" backwardCold backwardWarm

-- | Cache-key construction must not chain an unused remote arm inside an
--   imported file. Resolution already kept the local left arm.
unusedAlternativeInsideImportTest :: IO ()
unusedAlternativeInsideImportTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-unused-alt" $ \dir -> do
        Text.IO.writeFile (dir </> "local.dhall") "1"
        Text.IO.writeFile
            (dir </> "nested.dhall")
            "./local.dhall ? https://example.com/unused.dhall using ./missing-headers.dhall\n"
        Text.IO.writeFile (dir </> "parent.dhall") "./nested.dhall\n"

        parsed <-
            Core.throws (Parser.exprFromText "(test)" "./parent.dhall\n")
        let status = Import.emptyStatus dir
        loaded <-
            State.evalStateT (Import.loadWith parsed) status
        expected <- Dhall.inputExpr "1"
        assertNormalizedEqual
            "unused remote arm must not fail a nested local import"
            expected
            loaded

        loadedWarm <-
            State.evalStateT (Import.loadWith parsed) status
        assertNormalizedEqual "warm unused-arm load" loaded loadedWarm

-- | After the semantic cache is populated, a @?@ may keep a different arm.
--   The parent type must follow the arm that actually loaded.
selectedAlternativeCacheKeyTest :: IO ()
selectedAlternativeCacheKeyTest = withTempCache $ \cacheDir ->
    Temp.withSystemTempDirectory "dhall-selected-alt" $ \dir -> do
        let childPath = dir </> "child.dhall"
        let parentPath = dir </> "parent.dhall"

        hashedOne <- Dhall.inputExpr "1"
        let hashCode =
                Import.hashExpressionToCode
                    (Core.alphaNormalize (Core.denote hashedOne))

        Text.IO.writeFile
            childPath
            ("missing " <> hashCode <> " ? \"hello\"")
        Text.IO.writeFile parentPath "./child.dhall"

        before <- inputFile parentPath
        typBefore <- inferredType before
        assertEqual "fallback arm type" Core.Text typBefore
        assertNormalizedEqual
            "fallback arm value"
            (Core.TextLit (Core.Chunks [] "hello"))
            before

        Import.writeExpressionToSemanticCache
            (Core.alphaNormalize (Core.denote hashedOne))

        after <- inputFile parentPath
        typAfter <- inferredType after
        assertEqual
            "cached left arm must refresh the parent type"
            Core.Natural
            typAfter
        assertNormalizedEqual "cached left arm value" hashedOne after

        void (listCacheFiles cacheDir)

-- | An editor load skips hash verification. After the frozen child's source
--   type changes, the parent must not reuse the old cached type.
unverifiedFrozenChildParentTypeTest :: IO ()
unverifiedFrozenChildParentTypeTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-unverified-frozen" $ \dir -> do
        let childPath = dir </> "child.dhall"
        Text.IO.writeFile childPath "1\n"

        childParsed <-
            Core.throws (Parser.exprFromText "(test)" "./child.dhall\n")
        childLoaded <-
            Import.loadRelativeTo dir Import.IgnoreSemanticCache childParsed
        let childNF =
                Core.alphaNormalize
                    (Core.normalize (Core.denote childLoaded) :: Core.Expr Void Void)
            hashText = Import.hashExpressionToCode childNF

        parentParsed <-
            Core.throws
                ( Parser.exprFromText
                    "(test)"
                    ("{ n = ./child.dhall " <> hashText <> " }\n")
                )

        let editorStatus =
                Lens.Micro.set Import.verifySemanticHash False
                    $ Lens.Micro.set
                        Import.semanticCacheMode
                        Import.IgnoreSemanticCache
                    $ Import.emptyStatus dir

        first <- State.evalStateT (Import.loadWith parentParsed) editorStatus
        typFirst <- inferredType first
        expectedTyp1 <- Dhall.inputExpr "{ n : Natural }"
        assertEqual "initial unverified parent type" expectedTyp1 typFirst

        Text.IO.writeFile childPath "\"hello\"\n"

        second <- State.evalStateT (Import.loadWith parentParsed) editorStatus
        typSecond <- inferredType second
        expectedTyp2 <- Dhall.inputExpr "{ n : Text }"
        assertEqual
            "parent type must follow the frozen child's new source type"
            expectedTyp2
            typSecond

-- | An unwritable cache directory is a skipped write, not a failed import.
cacheIOFailureIsMissTest :: IO ()
cacheIOFailureIsMissTest =
    Temp.withSystemTempDirectory "dhall-cache-io" $ \cacheDir ->
        Temp.withSystemTempDirectory "dhall-cache-io-src" $ \dir -> do
            originalCache <- Environment.lookupEnv "XDG_CACHE_HOME"
            Directory.createDirectoryIfMissing True (semisemanticCacheDir cacheDir)
            Directory.setPermissions
                (semisemanticCacheDir cacheDir)
                ( Directory.setOwnerReadable True
                    ( Directory.setOwnerWritable False
                        ( Directory.setOwnerSearchable True
                            Directory.emptyPermissions
                        )
                    )
                )

            let restore = do
                    Directory.setPermissions
                        (semisemanticCacheDir cacheDir)
                        ( Directory.setOwnerReadable True
                            ( Directory.setOwnerWritable True
                                ( Directory.setOwnerSearchable True
                                    Directory.emptyPermissions
                                )
                            )
                        )
                    maybe
                        (Environment.unsetEnv "XDG_CACHE_HOME")
                        (Environment.setEnv "XDG_CACHE_HOME")
                        originalCache

            bracket
                (Environment.setEnv "XDG_CACHE_HOME" cacheDir)
                (const restore)
                $ \_ -> do
                    Text.IO.writeFile (dir </> "ok.dhall") "1 + 1\n"
                    parsed <-
                        Core.throws (Parser.exprFromText "(test)" "./ok.dhall\n")
                    outcome <-
                        try (Import.loadRelativeTo dir Import.UseSemanticCache parsed)
                            :: IO (Either SomeException (Core.Expr Src Void))
                    case outcome of
                        Left err ->
                            assertFailure
                                ("cache I/O failure must not fail the import: " <> show err)
                        Right loaded -> do
                            expected <- Dhall.inputExpr "1 + 1"
                            assertNormalizedEqual
                                "load succeeds when the cache cannot be written"
                                expected
                                loaded

-- | The first cache-directory failure reports a warning.
cacheDirectoryWarningTest :: IO ()
cacheDirectoryWarningTest =
    Temp.withSystemTempDirectory "dhall-cache-warn" $ \dir -> do
        let blocker = dir </> "not-a-cache-dir"
        Text.IO.writeFile blocker "not a directory"
        originalCache <- Environment.lookupEnv "XDG_CACHE_HOME"
        warnings <- newIORef []

        let restore =
                maybe
                    (Environment.unsetEnv "XDG_CACHE_HOME")
                    (Environment.setEnv "XDG_CACHE_HOME")
                    originalCache

        bracket
            (Environment.setEnv "XDG_CACHE_HOME" blocker)
            (const restore)
            $ \_ -> do
                Text.IO.writeFile (dir </> "ok.dhall") "True\n"
                parsed <-
                    Core.throws (Parser.exprFromText "(test)" "./ok.dhall\n")
                let status =
                        (Import.emptyStatus dir)
                            { Import._reportWarning =
                                \message -> modifyIORef' warnings (message :)
                            }
                _ <- State.evalStateT (Import.loadWith parsed) status
                reported <- readIORef warnings
                assertBool
                    ("first cache-directory failure should warn, got " <> show reported)
                    (not (null reported))

-- | A readable tag-1 marker is upgraded to tag 3 when the type can be inferred.
tag1MarkerUpgradeTest :: IO ()
tag1MarkerUpgradeTest = withTempCache $ \cacheDir -> do
    tempFile <- Temp.writeTempFile "." "upgrade.dhall" "1 + 1"
    void (inputFile tempFile)
    files <- overwriteCachePayloads cacheDir (ByteString.singleton 1)

    result <- inputFile tempFile
    expected <- Dhall.inputExpr "1 + 1"
    assertNormalizedEqual "tag-1 upgrade still evaluates" expected result

    traverse_
        (\file -> do
            bytes <- ByteString.readFile file
            assertEqual
                ("tag-1 marker should upgrade to tag 3 in " <> file)
                3
                (ByteString.head bytes)
        )
        files

    Directory.removeFile tempFile

-- | A raw wrapper can reuse the child's known type and store tag 3.
rawWrapperStoresTypeTest :: IO ()
rawWrapperStoresTypeTest = withTempCache $ \cacheDir ->
    Temp.withSystemTempDirectory "dhall-raw-wrapper" $ \dir -> do
        ByteString.writeFile (dir </> "note.txt") "abc"
        Text.IO.writeFile (dir </> "raw.dhall") "./note.txt as Text\n"

        void (inputFile (dir </> "raw.dhall"))
        files <- listCacheFiles cacheDir
        assertBool "raw wrapper should write a cache entry" (not (null files))
        traverse_
            (\file -> do
                bytes <- ByteString.readFile file
                assertEqual
                    ("raw wrapper should store the inferred type in " <> file)
                    3
                    (ByteString.head bytes)
            )
            files

-- | A tag-1 hit that still cannot recover a type must not rewrite the marker.
--
--   The file @x@ type-checks only in a starting context that binds @x@. After
--   a successful load, the disk entry is forced to tag 1. The next load keeps
--   the memoized context fingerprint, so it hits that entry, but type
--   recovery runs in an empty context and gives up. The marker and its
--   modification time must stay unchanged.
tag1NoRewriteWhenUpgradeGivesUpTest :: IO ()
tag1NoRewriteWhenUpgradeGivesUpTest = withTempCache $ \cacheDir ->
    Temp.withSystemTempDirectory "dhall-tag1-keep" $ \dir -> do
        Text.IO.writeFile (dir </> "uses-x.dhall") "x\n"
        parsed <-
            Core.throws (Parser.exprFromText "(test)" "./uses-x.dhall\n")
        let naturalCtx = Context.insert "x" Core.Natural Context.empty
            status0 =
                Lens.Micro.set Import.startingContext naturalCtx (Import.emptyStatus dir)

        (_, status1) <-
            State.runStateT (Import.loadWith parsed) status0
        files <- listCacheFiles cacheDir
        assertBool "context-typed file should write a cache entry" (not (null files))
        traverse_ (`ByteString.writeFile` ByteString.singleton 1) files

        let staleTime = read "2000-01-01 00:00:00 UTC"
        traverse_ (\file -> Directory.setModificationTime file staleTime) files

        -- White-box: keep the memoized fingerprint so the tag-1 entry still
        -- hits, but type recovery sees an empty context and cannot infer a
        -- type. A lens update of the starting context would recompute the
        -- fingerprint and miss this entry.
        let status2 =
                status1
                    { Import._startingContext = Context.empty
                    , Import._cache = Map.empty
                    , Import._importTypes = Map.empty
                    }
        -- Recovery gives up, so the later type-check of @x@ in an empty
        -- context may fail. The cache marker must still stay unchanged.
        _ <-
            try (State.evalStateT (Import.loadWith parsed) status2)
                :: IO (Either SomeException (Core.Expr Src Void))

        traverse_
            (\file -> do
                bytes <- ByteString.readFile file
                assertEqual
                    ("unrecovered tag-1 marker must stay tag 1 in " <> file)
                    (ByteString.singleton 1)
                    bytes
                mtime <- Directory.getModificationTime file
                assertEqual
                    ("unrecovered tag-1 marker must not be rewritten in " <> file)
                    staleTime
                    mtime
            )
            files

-- | Unknown tags, including the retired tag 0, are misses.
unknownTagIsMissTest :: IO ()
unknownTagIsMissTest = withTempCache $ \cacheDir -> do
    tempFile <- Temp.writeTempFile "." "unknown.dhall" "True"
    void (inputFile tempFile)
    files <- overwriteCachePayloads cacheDir (ByteString.singleton 0)

    result <- inputFile tempFile
    expected <- Dhall.inputExpr "True"
    assertNormalizedEqual "unknown tag still loads from source" expected result

    traverse_
        (\file -> do
            bytes <- ByteString.readFile file
            assertBool
                ("unknown tag should be replaced by a current payload in " <> file)
                (ByteString.head bytes == 1 || ByteString.head bytes == 3)
        )
        files

    Directory.removeFile tempFile

-- | A tag-3 entry whose type body does not decode is recovered from source.
invalidTag3BodyRecoveryTest :: IO ()
invalidTag3BodyRecoveryTest = withTempCache $ \cacheDir -> do
    tempFile <- Temp.writeTempFile "." "invalid-type.dhall" "True"
    void (inputFile tempFile)
    files <- overwriteCachePayloads cacheDir (ByteString.pack [3, 0, 1, 2, 3])

    result <- inputFile tempFile
    expected <- Dhall.inputExpr "True"
    assertNormalizedEqual "invalid tag-3 body still loads" expected result
    typ <- inferredType result
    assertEqual "invalid tag-3 recovery keeps the type" Core.Bool typ

    traverse_
        (\file -> do
            bytes <- ByteString.readFile file
            assertEqual
                ("invalid tag-3 body should be replaced in " <> file)
                3
                (ByteString.head bytes)
            assertBool
                "recovered type payload should decode"
                (ByteString.length bytes > 1)
        )
        files

    Directory.removeFile tempFile

-- | A verified frozen child must contribute the same parent edge on a source
--   load and on a later semantic-cache hit.
frozenChildParentCacheKeyStableTest :: IO ()
frozenChildParentCacheKeyStableTest = withTempCache $ \cacheDir ->
    Temp.withSystemTempDirectory "dhall-frozen-parent-key" $ \dir -> do
        Text.IO.writeFile (dir </> "child.dhall") "1\n"
        childNF <- Dhall.inputExpr "1"
        let hashText =
                Import.hashExpressionToCode
                    ( Core.alphaNormalize
                        (Core.normalize (Core.denote childNF) :: Core.Expr Void Void)
                    )
        Text.IO.writeFile
            (dir </> "parent.dhall")
            ("{ n = ./child.dhall " <> hashText <> " }\n")

        let loadParent = do
                parsed <-
                    Core.throws (Parser.exprFromText "(test)" "./parent.dhall\n")
                Import.loadRelativeTo dir Import.UseSemanticCache parsed

        first <- loadParent
        typFirst <- inferredType first
        expectedTyp <- Dhall.inputExpr "{ n : Natural }"
        assertEqual "first frozen-parent type" expectedTyp typFirst
        filesAfterFirst <- sort <$> listCacheFiles cacheDir
        assertBool
            "first load should write parent cache entries"
            (not (null filesAfterFirst))

        second <- loadParent
        typSecond <- inferredType second
        assertEqual "second frozen-parent type" expectedTyp typSecond
        filesAfterSecond <- sort <$> listCacheFiles cacheDir
        assertEqual
            "a semantic-cache hit of the frozen child must not create a new parent key"
            filesAfterFirst
            filesAfterSecond

        third <- loadParent
        typThird <- inferredType third
        assertEqual "third frozen-parent type" expectedTyp typThird
        filesAfterThird <- sort <$> listCacheFiles cacheDir
        assertEqual
            "later loads must keep the same parent cache files"
            filesAfterSecond
            filesAfterThird

-- | `--no-remote` must not reject a nested file whose unused arm is remote.
unusedAlternativeRejectRemoteTest :: IO ()
unusedAlternativeRejectRemoteTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-unused-noremote" $ \dir -> do
        Text.IO.writeFile (dir </> "local.dhall") "1"
        Text.IO.writeFile
            (dir </> "nested.dhall")
            "./local.dhall ? https://example.com/unused.dhall\n"
        Text.IO.writeFile (dir </> "parent.dhall") "./nested.dhall\n"

        parsed <-
            Core.throws (Parser.exprFromText "(test)" "./parent.dhall\n")
        let status =
                Lens.Micro.set
                    Import.remoteImportMode
                    Import.RejectRemoteImports
                    (Import.emptyStatus dir)
        loaded <-
            State.evalStateT (Import.loadWith parsed) status
        expected <- Dhall.inputExpr "1"
        assertNormalizedEqual
            "unused remote arm must not fail under RejectRemoteImports"
            expected
            loaded

-- | An API-built @?@ without a 'Src' note must still drop the unused arm
--   without chaining it.
unnotedUnusedAlternativeTest :: IO ()
unnotedUnusedAlternativeTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-unnoted-alt" $ \dir -> do
        Text.IO.writeFile (dir </> "local.dhall") "1"
        parsed <-
            Core.throws
                ( Parser.exprFromText
                    "(test)"
                    "./local.dhall ? https://example.com/unused.dhall using ./missing-headers.dhall\n"
                )
        let unnoted = Core.shallowDenote parsed
            status =
                Lens.Micro.set
                    Import.remoteImportMode
                    Import.RejectRemoteImports
                    (Import.emptyStatus dir)
        loaded <-
            State.evalStateT (Import.loadWith unnoted) status
        expected <- Dhall.inputExpr "1"
        assertNormalizedEqual
            "unnoted unused remote arm must not fail the load"
            expected
            loaded

-- | Reusing a Status after the starting context changes must not keep the
--   old cached type.
reusedStatusContextChangeTest :: IO ()
reusedStatusContextChangeTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-reuse-ctx" $ \dir -> do
        Text.IO.writeFile (dir </> "uses-x.dhall") "x\n"
        parsed <-
            Core.throws (Parser.exprFromText "(test)" "./uses-x.dhall\n")
        let naturalCtx = Context.insert "x" Core.Natural Context.empty
            textCtx = Context.insert "x" Core.Text Context.empty
            status0 =
                Lens.Micro.set Import.startingContext naturalCtx (Import.emptyStatus dir)

        (loadedNatural, status1) <-
            State.runStateT (Import.loadWith parsed) status0
        checkedNatural <-
            State.evalStateT (Import.typecheckLoaded parsed loadedNatural) status1
        typNatural <- case checkedNatural of
            Left err ->
                assertFailure ("first reused-status typecheck failed: " <> show err)
            Right typ ->
                return typ
        assertEqual "first reused-status type" Core.Natural typNatural

        let status2 = Lens.Micro.set Import.startingContext textCtx status1
        assertBool
            "starting-context change clears stored merkle edges"
            (null (Map.toList (Import._merkleHashCache status2)))
        (loadedText, status3) <-
            State.runStateT (Import.loadWith parsed) status2
        checkedText <-
            State.evalStateT (Import.typecheckLoaded parsed loadedText) status3
        typText <- case checkedText of
            Left err ->
                assertFailure ("reused Status typecheck failed: " <> show err)
            Right typ ->
                return typ
        assertEqual
            "reused Status must type the file in the new starting context"
            Core.Text
            typText

-- | Cached values already have substitutions applied. Reusing a Status after
--   the substitution map changes must reload with the new map.
reusedStatusSubstitutionChangeTest :: IO ()
reusedStatusSubstitutionChangeTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-reuse-subst" $ \dir -> do
        Text.IO.writeFile (dir </> "uses-foo.dhall") "Foo\n"
        parsed <-
            Core.throws (Parser.exprFromText "(test)" "./uses-foo.dhall\n")
        let firstSubst = Map.fromList [("Foo", Core.NaturalLit 1)]
            secondSubst = Map.fromList [("Foo", Core.NaturalLit 2)]
            status0 =
                Lens.Micro.set Import.substitutions firstSubst (Import.emptyStatus dir)

        (loadedFirst, status1) <-
            State.runStateT (Import.loadWith parsed) status0
        assertNormalizedEqual
            "first substitution value"
            (Core.NaturalLit 1)
            loadedFirst

        let status2 = Lens.Micro.set Import.substitutions secondSubst status1
        loadedSecond <-
            State.evalStateT (Import.loadWith parsed) status2
        assertNormalizedEqual
            "reused Status must apply the new substitutions"
            (Core.NaturalLit 2)
            loadedSecond

-- | Root substitutions rewrite an unnoted @?@.  The path record must still
--   select the arm that loaded.
unnotedSubstitutedAlternativeTest :: IO ()
unnotedSubstitutedAlternativeTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-unnoted-subst" $ \dir -> do
        Text.IO.writeFile
            (dir </> "headers.dhall")
            "[{ mapKey = \"X\", mapValue = \"Y\" }]\n"
        parsed <-
            Core.throws
                ( Parser.exprFromText
                    "(test)"
                    "https://example.com/value.dhall using ./headers.dhall ? Foo\n"
                )
        let unnoted = Core.shallowDenote parsed
            status =
                Lens.Micro.set
                    Import.substitutions
                    (Map.fromList [("Foo", Core.BoolLit True)])
                    (Import.emptyStatus dir)
                        { Import._remote = \_ -> return "1\n"
                        }
        (loaded, status') <-
            State.runStateT (Import.loadWith unnoted) status
        checked <-
            State.evalStateT
                (Import.typecheckWithAlreadyCheckedImports Context.empty unnoted)
                status'
        case checked of
            Just (Right typ) ->
                assertEqual "substituted unnoted alternative type" Core.Natural typ
            other ->
                assertFailure
                    ("substituted unnoted alternative should type-check compositionally: " <> show other)
        assertNormalizedEqual "substituted unnoted alternative value" (Core.NaturalLit 1) loaded

-- | Two copies of the same unnoted @?@ must keep separate arm records.
identicalUnnotedAlternativesTest :: IO ()
identicalUnnotedAlternativesTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-identical-alts" $ \dir -> do
        Text.IO.writeFile (dir </> "local.dhall") "1\n"
        parsed <-
            Core.throws
                (Parser.exprFromText "(test)" "./local.dhall ? ./missing.dhall\n")
        let alt = Core.shallowDenote parsed
            expr =
                Core.RecordLit
                    ( Map.fromList
                        [ ("x", Core.makeRecordField alt)
                        , ("y", Core.makeRecordField alt)
                        ]
                    )
            status = Import.emptyStatus dir
        (loaded, status') <-
            State.runStateT (Import.loadWith expr) status
        let pathArms =
                [ arm
                | ((_, Import.ResolvedAltPath _), arm) <-
                    Map.toList (Import._resolvedAlts status')
                ]
        assertEqual "identical unnoted alternatives record two paths" 2 (length pathArms)
        checked <-
            State.evalStateT
                (Import.typecheckWithAlreadyCheckedImports Context.empty expr)
                status'
        case checked of
            Just (Right _) ->
                return ()
            other ->
                assertFailure
                    ("identical unnoted alternatives should type-check: " <> show other)
        expected <- Dhall.inputExpr "{ x = 1, y = 1 }"
        assertNormalizedEqual "identical unnoted alternatives value" expected loaded

-- | After the arm record is dropped, compositional checking must decline
--   instead of guessing the kept arm from cache membership.
missingArmRecordDeclinesCheckTest :: IO ()
missingArmRecordDeclinesCheckTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-missing-alt-record" $ \dir -> do
        Text.IO.writeFile
            (dir </> "headers.dhall")
            "[{ mapKey = \"X\", mapValue = \"Y\" }]\n"
        parsed <-
            Core.throws
                ( Parser.exprFromText
                    "(test)"
                    "https://example.com/value.dhall using ./headers.dhall ? True\n"
                )
        let status =
                (Import.emptyStatus dir)
                    { Import._remote = \_ -> return "1\n"
                    }
        (loaded, status') <-
            State.runStateT (Import.loadWith parsed) status
        let statusNoAlts = status' { Import._resolvedAlts = Map.empty }
        checked <-
            State.evalStateT
                (Import.typecheckWithAlreadyCheckedImports Context.empty parsed)
                statusNoAlts
        case checked of
            Nothing ->
                return ()
            other ->
                assertFailure
                    ( "missing arm records must decline compositional checking, got "
                        <> show other
                    )
        assertNormalizedEqual "header remote load value" (Core.NaturalLit 1) loaded

-- | Changing substitutions through the lens must drop leftover source text.
reusedStatusClearsImportSourcesTest :: IO ()
reusedStatusClearsImportSourcesTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-reuse-sources" $ \dir -> do
        Text.IO.writeFile (dir </> "uses-foo.dhall") "Foo\n"
        parsed <-
            Core.throws (Parser.exprFromText "(test)" "./uses-foo.dhall\n")
        let status0 =
                Lens.Micro.set
                    Import.substitutions
                    (Map.fromList [("Foo", Core.NaturalLit 1)])
                    (Import.emptyStatus dir)
        (_, status1) <-
            State.runStateT (Import.loadWith parsed) status0
        assertBool
            "first load records import sources"
            (not (null (Map.toList (Import._importSources status1))))
        let status2 =
                Lens.Micro.set
                    Import.substitutions
                    (Map.fromList [("Foo", Core.NaturalLit 2)])
                    status1
        assertBool
            "substitution change clears leftover import sources"
            (null (Map.toList (Import._importSources status2)))

-- | With verification off, a semantic-cache hit returns the cached normal
--   form and a miss returns source.  The parent type follows that product.
unverifiedHitAndMissParentTypeTest :: IO ()
unverifiedHitAndMissParentTypeTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-unverified-hit-miss" $ \dir -> do
        let childPath = dir </> "child.dhall"
        Text.IO.writeFile childPath "1\n"
        childNF <- Dhall.inputExpr "1"
        let hashText =
                Import.hashExpressionToCode
                    ( Core.alphaNormalize
                        (Core.normalize (Core.denote childNF) :: Core.Expr Void Void)
                    )
        parentParsed <-
            Core.throws
                ( Parser.exprFromText
                    "(test)"
                    ("{ n = ./child.dhall " <> hashText <> " }\n")
                )
        let editorMiss =
                Lens.Micro.set Import.verifySemanticHash False
                    $ Lens.Micro.set
                        Import.semanticCacheMode
                        Import.IgnoreSemanticCache
                    $ Import.emptyStatus dir
            editorHit =
                Lens.Micro.set Import.verifySemanticHash False
                    $ Import.emptyStatus dir
        missed <- State.evalStateT (Import.loadWith parentParsed) editorMiss
        typMiss <- inferredType missed
        expectedNatural <- Dhall.inputExpr "{ n : Natural }"
        assertEqual "unverified miss parent type" expectedNatural typMiss

        -- An unhashed child load does not write the semantic cache.  A
        -- verified parent load does, because the child is hash-protected.
        _ <-
            State.evalStateT
                (Import.loadWith parentParsed)
                (Import.emptyStatus dir)

        hit <- State.evalStateT (Import.loadWith parentParsed) editorHit
        typHit <- inferredType hit
        assertEqual "unverified hit parent type" expectedNatural typHit

        Text.IO.writeFile childPath "\"hello\"\n"

        hitAfterChange <- State.evalStateT (Import.loadWith parentParsed) editorHit
        typHitAfterChange <- inferredType hitAfterChange
        assertEqual
            "semantic-cache hit keeps the cached parent type"
            expectedNatural
            typHitAfterChange

        missAfterChange <- State.evalStateT (Import.loadWith parentParsed) editorMiss
        typMissAfterChange <- inferredType missAfterChange
        expectedText <- Dhall.inputExpr "{ n : Text }"
        assertEqual
            "unverified miss follows the frozen child's new source type"
            expectedText
            typMissAfterChange

-- | With verification off, a hashed child is a source product.  After the
--   caller drops loaded products, a reused Status must follow the new source.
reusedStatusUnverifiedHashedChildTest :: IO ()
reusedStatusUnverifiedHashedChildTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-reuse-unverified-hash" $ \dir -> do
        let childPath = dir </> "child.dhall"
        Text.IO.writeFile childPath "1\n"
        childNF <- Dhall.inputExpr "1"
        let hashText =
                Import.hashExpressionToCode
                    ( Core.alphaNormalize
                        (Core.normalize (Core.denote childNF) :: Core.Expr Void Void)
                    )
        parentParsed <-
            Core.throws
                ( Parser.exprFromText
                    "(test)"
                    ("{ n = ./child.dhall " <> hashText <> " }\n")
                )
        let status0 =
                Lens.Micro.set Import.semanticCacheMode Import.IgnoreSemanticCache
                    $ Lens.Micro.set Import.verifySemanticHash False
                    $ Import.emptyStatus dir
        (first, status1) <-
            State.runStateT (Import.loadWith parentParsed) status0
        typFirst <- inferredType first
        expectedNatural <- Dhall.inputExpr "{ n : Natural }"
        assertEqual "initial reused unverified parent type" expectedNatural typFirst

        Text.IO.writeFile childPath "\"hello\"\n"

        let status2 =
                status1
                    { Import._cache = Map.empty
                    , Import._importTypes = Map.empty
                    , Import._merkleHashCache = Map.empty
                    , Import._resolvedAlts = Map.empty
                    , Import._graph = []
                    }
        second <- State.evalStateT (Import.loadWith parentParsed) status2
        typSecond <- inferredType second
        expectedText <- Dhall.inputExpr "{ n : Text }"
        assertEqual
            "cleared reused Status must follow the hashed child's new source"
            expectedText
            typSecond

-- | Changing semantic-cache mode through the lens drops loaded products.
reusedStatusSemanticCacheModeTest :: IO ()
reusedStatusSemanticCacheModeTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-reuse-semantic-mode" $ \dir -> do
        Text.IO.writeFile (dir </> "child.dhall") "1\n"
        parsed <-
            Core.throws (Parser.exprFromText "(test)" "./child.dhall\n")
        let status0 = Import.emptyStatus dir
        (_, status1) <-
            State.runStateT (Import.loadWith parsed) status0
        assertBool
            "first load records the child"
            (not (null (Map.toList (Import._cache status1))))
        let status2 =
                Lens.Micro.set
                    Import.semanticCacheMode
                    Import.IgnoreSemanticCache
                    status1
        assertBool
            "semantic-cache mode change clears loaded products"
            (null (Map.toList (Import._cache status2)))

-- | 'loadWithStatus' must drop a reused Status cache when the mode changes.
--   Otherwise a semantic-cache product can survive @IgnoreSemanticCache@.
loadWithStatusClearsReusedCacheTest :: IO ()
loadWithStatusClearsReusedCacheTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-loadwithstatus-mode" $ \dir -> do
        let childPath = dir </> "child.dhall"
        Text.IO.writeFile childPath "1\n"
        childNF <- Dhall.inputExpr "1"
        let hashText =
                Import.hashExpressionToCode
                    ( Core.alphaNormalize
                        (Core.normalize (Core.denote childNF) :: Core.Expr Void Void)
                    )
        parsed <-
            Core.throws
                (Parser.exprFromText "(test)" ("./child.dhall " <> hashText <> "\n"))

        _ <- Import.loadWithStatus (Import.emptyStatus dir) Import.UseSemanticCache parsed

        Text.IO.writeFile childPath "2\n"

        (_, status1) <-
            State.runStateT
                (Import.loadWith parsed)
                (Import.emptyStatus dir)
        outcome <-
            try
                ( Import.loadWithStatus
                    status1
                    Import.IgnoreSemanticCache
                    parsed
                )
                :: IO (Either SomeException (Core.Expr Src Void))
        case outcome of
            Left _ ->
                return ()
            Right loaded ->
                assertFailure
                    ( "IgnoreSemanticCache must reload the changed source and reject the hash, got "
                        <> show loaded
                    )

-- | Two noted alternatives that share a dummy source span must still keep
--   the arm that loaded in each copy.
sharedDummySrcAlternativesTest :: IO ()
sharedDummySrcAlternativesTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-dummy-src-alts" $ \dir -> do
        Text.IO.writeFile (dir </> "local.dhall") "1\n"
        leftParsed <-
            Core.throws
                (Parser.exprFromText "(test)" "./local.dhall ? ./missing.dhall\n")
        rightParsed <-
            Core.throws
                (Parser.exprFromText "(test)" "./missing.dhall ? ./local.dhall\n")
        expr <-
            case leftParsed of
                Core.Note src _ ->
                    return
                        ( Core.RecordLit
                            ( Map.fromList
                                [ ( "x"
                                  , Core.makeRecordField
                                        (Core.Note src (Core.shallowDenote leftParsed))
                                  )
                                , ( "y"
                                  , Core.makeRecordField
                                        (Core.Note src (Core.shallowDenote rightParsed))
                                  )
                                ]
                            )
                        )
                _ ->
                    assertFailure "parsed alternative should carry a source span"
                        >> return leftParsed
        let status =
                Lens.Micro.set
                    Import.remoteImportMode
                    Import.RejectRemoteImports
                    (Import.emptyStatus dir)
        (loaded, status') <-
            State.runStateT (Import.loadWith expr) status
        checked <-
            State.evalStateT
                (Import.typecheckWithAlreadyCheckedImports Context.empty expr)
                status'
        case checked of
            Just (Right _) ->
                return ()
            other ->
                assertFailure
                    ("shared dummy spans should type-check: " <> show other)
        expected <- Dhall.inputExpr "{ x = 1, y = 1 }"
        assertNormalizedEqual "shared dummy spans value" expected loaded

-- | Path keys must still find a @?@ nested under @let@, a list, or @merge@.
unusedAlternativeUnderLetListMergeTest :: IO ()
unusedAlternativeUnderLetListMergeTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-alt-let-list-merge" $ \dir -> do
        Text.IO.writeFile (dir </> "local.dhall") "1\n"
        let status =
                Lens.Micro.set
                    Import.remoteImportMode
                    Import.RejectRemoteImports
                    (Import.emptyStatus dir)
            loadAndCheck label text expectedText = do
                parsed <-
                    Core.throws (Parser.exprFromText "(test)" text)
                (loaded, status') <-
                    State.runStateT (Import.loadWith parsed) status
                checked <-
                    State.evalStateT
                        ( Import.typecheckWithAlreadyCheckedImports
                            Context.empty
                            parsed
                        )
                        status'
                case checked of
                    Just (Right _) ->
                        return ()
                    other ->
                        assertFailure
                            ( label
                                <> " unused remote should type-check: "
                                <> show other
                            )
                expected <- Dhall.inputExpr expectedText
                assertNormalizedEqual (label <> " unused remote value") expected loaded

        loadAndCheck
            "let"
            "let x = ./local.dhall ? https://example.com/unused.dhall in x\n"
            "1"
        loadAndCheck
            "list"
            "[./local.dhall ? https://example.com/unused.dhall]\n"
            "[1]"
        loadAndCheck
            "merge"
            "merge { Left = ./local.dhall ? https://example.com/unused.dhall, Right = 2 } (< Left | Right >.Left)\n"
            "1"

-- | The same unused-arm walk must work when the @?@ has no source span.
unnotedUnusedAlternativeUnderLetListMergeTest :: IO ()
unnotedUnusedAlternativeUnderLetListMergeTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-unnoted-alt-let-list-merge" $ \dir -> do
        Text.IO.writeFile (dir </> "local.dhall") "1\n"
        let status =
                Lens.Micro.set
                    Import.remoteImportMode
                    Import.RejectRemoteImports
                    (Import.emptyStatus dir)
            loadAndCheck label text expectedText = do
                parsed <-
                    Core.throws (Parser.exprFromText "(test)" text)
                let unnoted = stripNotes parsed
                (loaded, status') <-
                    State.runStateT (Import.loadWith unnoted) status
                checked <-
                    State.evalStateT
                        ( Import.typecheckWithAlreadyCheckedImports
                            Context.empty
                            unnoted
                        )
                        status'
                case checked of
                    Just (Right _) ->
                        return ()
                    other ->
                        assertFailure
                            ( label
                                <> " unnoted unused remote should type-check: "
                                <> show other
                            )
                expected <- Dhall.inputExpr expectedText
                assertNormalizedEqual
                    (label <> " unnoted unused remote value")
                    expected
                    loaded

        loadAndCheck
            "let"
            "let x = ./local.dhall ? https://example.com/unused.dhall in x\n"
            "1"
        loadAndCheck
            "list"
            "[./local.dhall ? https://example.com/unused.dhall]\n"
            "[1]"
        loadAndCheck
            "merge"
            "merge { Left = ./local.dhall ? https://example.com/unused.dhall, Right = 2 } (< Left | Right >.Left)\n"
            "1"

stripNotes :: Core.Expr Src Core.Import -> Core.Expr Src Core.Import
stripNotes (Core.Note _ inner) =
    stripNotes inner
stripNotes expr =
    Lens.Micro.over Core.subExpressions stripNotes expr

-- | A reused cache that lost loaded-product edges must not key a parent by
--   the child's declared digest. With verification off, the loaded product
--   is the source tree, which can differ from that digest.
missingEdgeHashDoesNotReuseDeclaredHashTest :: IO ()
missingEdgeHashDoesNotReuseDeclaredHashTest = withTempCache $ \cacheDir ->
    Temp.withSystemTempDirectory "dhall-missing-edge" $ \dir -> do
        Text.IO.writeFile (dir </> "child.dhall") "1 + 1\n"
        childNF <- Dhall.inputExpr "2"
        let hashText =
                Import.hashExpressionToCode
                    ( Core.alphaNormalize
                        (Core.normalize (Core.denote childNF) :: Core.Expr Void Void)
                    )
        Text.IO.writeFile
            (dir </> "parent.dhall")
            ("{ n = ./child.dhall " <> hashText <> " }\n")
        parentParsed <-
            Core.throws (Parser.exprFromText "(test)" "./parent.dhall\n")
        let verifiedStatus = Import.emptyStatus dir
        _ <- State.evalStateT (Import.loadWith parentParsed) verifiedStatus
        filesAfterVerified <- listCacheFiles cacheDir
        assertBool
            "verified parent load should write a cache entry"
            (not (null filesAfterVerified))

        let editorStatus =
                Lens.Micro.set Import.verifySemanticHash False
                    $ Lens.Micro.set
                        Import.semanticCacheMode
                        Import.IgnoreSemanticCache
                    $ Import.emptyStatus dir
        (_, status1) <-
            State.runStateT (Import.loadWith parentParsed) editorStatus
        filesAfterSource <- listCacheFiles cacheDir

        let strippedCache =
                fmap
                    (\sem -> sem { Import.importEdgeHash = Nothing })
                    ( Map.fromList
                        [ (chained, sem)
                        | (chained, sem) <- Map.toList (Import._cache status1)
                        , let Import.Chained imp = chained
                        , "child.dhall"
                            `Text.isInfixOf` Import.prettyImport imp
                        ]
                    )
            status2 =
                status1
                    { Import._cache = strippedCache
                    , Import._merkleHashCache = Map.empty
                    , Import._importTypes = Map.empty
                    }
        _ <- State.evalStateT (Import.loadWith parentParsed) status2
        filesAfterReuse <- listCacheFiles cacheDir
        assertBool
            "missing edge hashes must not reuse the declared-hash parent key"
            (not (null (filesAfterReuse \\ filesAfterVerified)))
        assertBool
            "missing edge hashes must name the loaded source product"
            (not (null (filesAfterReuse \\ filesAfterSource)))
        reused <- State.evalStateT (Import.loadWith parentParsed) status2
        typReused <- inferredType reused
        expectedTyp <- Dhall.inputExpr "{ n : Natural }"
        assertEqual
            "missing-edge reuse keeps the unverified parent type"
            expectedTyp
            typReused

-- | Drop every recorded @?@ arm after resolution so the loader cannot
--   name the kept arm.
dropResolvedAlts :: Import.Status -> Import.Status
dropResolvedAlts status =
    status
        { Import._resolveImports = \expr -> do
            resolved <- Import._resolveImports status expr
            State.modify' (\s -> s { Import._resolvedAlts = Map.empty })
            return resolved
        }

-- | An unknown kept arm skips that file's disk cache. The parent key must
--   still follow the child's loaded product, not a path-only sentinel.
unknownArmUsesLoadedProductEdgeTest :: IO ()
unknownArmUsesLoadedProductEdgeTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-unknown-arm-edge" $ \dir -> do
        Text.IO.writeFile (dir </> "left.dhall") "1\n"
        Text.IO.writeFile (dir </> "right.dhall") "True\n"
        Text.IO.writeFile
            (dir </> "child.dhall")
            "./left.dhall ? ./right.dhall\n"
        Text.IO.writeFile (dir </> "parent.dhall") "{ n = ./child.dhall }\n"
        parentParsed <-
            Core.throws (Parser.exprFromText "(test)" "./parent.dhall\n")

        let status0 = dropResolvedAlts (Import.emptyStatus dir)
        first <- State.evalStateT (Import.loadWith parentParsed) status0
        typFirst <- inferredType first
        expectedNatural <- Dhall.inputExpr "{ n : Natural }"
        assertEqual "initial unknown-arm parent type" expectedNatural typFirst

        Text.IO.writeFile (dir </> "left.dhall") "\"hello\"\n"

        let status1 = dropResolvedAlts (Import.emptyStatus dir)
        second <- State.evalStateT (Import.loadWith parentParsed) status1
        typSecond <- inferredType second
        expectedText <- Dhall.inputExpr "{ n : Text }"
        assertEqual
            "unknown-arm parent type must follow the child's new product"
            expectedText
            typSecond

-- | A reused cache that lost stored edges must name the child by the
--   cached product. Changing that product must refresh the parent type.
missingEdgeHashFollowsCachedProductTest :: IO ()
missingEdgeHashFollowsCachedProductTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-missing-edge-product" $ \dir -> do
        Text.IO.writeFile (dir </> "child.dhall") "1\n"
        Text.IO.writeFile (dir </> "parent.dhall") "{ n = ./child.dhall }\n"
        parentParsed <-
            Core.throws (Parser.exprFromText "(test)" "./parent.dhall\n")
        (_, status1) <-
            State.runStateT
                (Import.loadWith parentParsed)
                (Import.emptyStatus dir)

        let withoutParent =
                Map.fromList
                    [ ( chained
                      , sem { Import.importEdgeHash = Nothing }
                      )
                    | (chained, sem) <- Map.toList (Import._cache status1)
                    , let Import.Chained imp = chained
                    , not
                        ( "parent.dhall"
                            `Text.isInfixOf` Import.prettyImport imp
                        )
                    ]
            reused status cache =
                status
                    { Import._cache = cache
                    , Import._merkleHashCache = Map.empty
                    , Import._importTypes = Map.empty
                    }
        firstReuse <-
            State.evalStateT
                (Import.loadWith parentParsed)
                (reused status1 withoutParent)
        typFirst <- inferredType firstReuse
        expectedNatural <- Dhall.inputExpr "{ n : Natural }"
        assertEqual
            "missing-edge reuse keeps the cached child type"
            expectedNatural
            typFirst

        let textProduct =
                Map.mapWithKey
                    ( \chained sem ->
                        let Import.Chained imp = chained
                        in  if "child.dhall"
                                `Text.isInfixOf` Import.prettyImport imp
                                then
                                    sem
                                        { Import.importSemantics =
                                            Core.TextLit (Core.Chunks [] "hello")
                                        , Import.importEdgeHash = Nothing
                                        }
                                else sem
                    )
                    withoutParent
        secondReuse <-
            State.evalStateT
                (Import.loadWith parentParsed)
                (reused status1 textProduct)
        typSecond <- inferredType secondReuse
        expectedText <- Dhall.inputExpr "{ n : Text }"
        assertEqual
            "parent type must follow the cached child's new product"
            expectedText
            typSecond

-- | Changing the starting context through the lens must drop merkle edges
--   computed under the previous context.
startingContextLensDropsMerkleEdgesTest :: IO ()
startingContextLensDropsMerkleEdgesTest = withTempCache $ \_cacheDir ->
    Temp.withSystemTempDirectory "dhall-context-merkle" $ \dir -> do
        Text.IO.writeFile (dir </> "uses-x.dhall") "x\n"
        parsed <-
            Core.throws (Parser.exprFromText "(test)" "./uses-x.dhall\n")
        let naturalCtx = Context.insert "x" Core.Natural Context.empty
            textCtx = Context.insert "x" Core.Text Context.empty
            status0 =
                Lens.Micro.set Import.startingContext naturalCtx (Import.emptyStatus dir)
        (_, status1) <-
            State.runStateT (Import.loadWith parsed) status0
        assertBool
            "first load stores merkle edges"
            (not (null (Map.toList (Import._merkleHashCache status1))))
        let status2 = Lens.Micro.set Import.startingContext textCtx status1
        assertBool
            "context lens clears merkle edges"
            (null (Map.toList (Import._merkleHashCache status2)))
        assertBool
            "context lens drops stored edge hashes from the memory cache"
            ( all
                (\sem -> Import.importEdgeHash sem == Nothing)
                (Map.elems (Import._cache status2))
            )

-- | A file with no @?@ keeps its parsed tree.  The cache key and grafted
--   value must still match a later reload.
noAlternativeImportCachesTest :: IO ()
noAlternativeImportCachesTest = withTempCache $ \cacheDir ->
    Temp.withSystemTempDirectory "dhall-no-alt" $ \dir -> do
        let childPath = dir </> "child.dhall"
        let parentPath = dir </> "parent.dhall"
        Text.IO.writeFile childPath "let x = 1 in let y = x in y\n"
        Text.IO.writeFile parentPath "./child.dhall\n"

        first <- inputFile parentPath
        filesAfterFirst <- listCacheFiles cacheDir
        assertBool
            "a file with no alternative should write a semisemantic cache entry"
            (not (null filesAfterFirst))
        assertNormalizedEqual
            "no-alternative import value"
            (Core.NaturalLit 1)
            first

        second <- inputFile parentPath
        assertNormalizedEqual
            "cached no-alternative reload should keep the value"
            first
            second
        typ <- inferredType second
        assertEqual "cached no-alternative reload should keep the type" Core.Natural typ

-- | After unused @?@ arms are dropped once, a cache hit must still graft
--   the arm that loaded.
cachedAlternativeKeepsLoadedArmTest :: IO ()
cachedAlternativeKeepsLoadedArmTest = withTempCache $ \cacheDir ->
    Temp.withSystemTempDirectory "dhall-cached-alt" $ \dir -> do
        Text.IO.writeFile (dir </> "local.dhall") "1\n"
        Text.IO.writeFile
            (dir </> "child.dhall")
            "./local.dhall ? ./missing.dhall\n"
        Text.IO.writeFile (dir </> "parent.dhall") "./child.dhall\n"

        first <- inputFile (dir </> "parent.dhall")
        filesAfterFirst <- listCacheFiles cacheDir
        assertBool
            "the kept alternative should write a semisemantic cache entry"
            (not (null filesAfterFirst))
        assertNormalizedEqual
            "kept alternative value"
            (Core.NaturalLit 1)
            first

        second <- inputFile (dir </> "parent.dhall")
        assertNormalizedEqual
            "cached alternative reload should keep the loaded arm"
            first
            second
        typ <- inferredType second
        assertEqual "cached alternative reload should keep the type" Core.Natural typ
