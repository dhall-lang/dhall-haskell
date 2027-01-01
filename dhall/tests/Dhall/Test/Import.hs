{-# LANGUAGE CPP               #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications  #-}

module Dhall.Test.Import where

import Control.Exception (Exception, SomeException)
import Data.Foldable     (for_)
import qualified Data.IORef as IORef
import Data.Text         (Text)
import Dhall.Main        (Options (logFlags), parserInfoOptions)
import Options.Applicative
    ( ParserResult (..)
    , defaultPrefs
    , execParserPure
    , renderFailure
    )
import Data.Void         (Void)
#if __GLASGOW_HASKELL__ >= 906
import Data.Default      (def)
#endif
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath    ((</>))
import System.Timeout     (timeout)
import Test.Tasty         (TestTree)

import qualified Control.Exception                as Exception
import qualified Control.Monad.Trans.State.Strict as State
import qualified Data.ByteString.Char8            as ByteString.Char8
import qualified Data.List                        as List
import qualified Data.Text                        as Text
import qualified Data.Text.IO                     as Text.IO
import qualified Dhall.Core                       as Core
import qualified Dhall.Crypto
import qualified Dhall.Map                        as Map
import qualified Dhall
import qualified Lens.Micro                       as Lens
import qualified Dhall.Context                    as Context
import qualified Dhall.Import                     as Import
import qualified Dhall.Parser                     as Parser
import qualified Dhall.TypeCheck                  as TypeCheck
import qualified Dhall.Test.Util                  as Test.Util
import qualified System.Directory                 as Directory
import qualified System.FilePath                  as FilePath
import qualified System.IO.Temp                   as Temp
import qualified Test.Tasty                       as Tasty
import qualified Test.Tasty.HUnit                 as Tasty.HUnit
import qualified Turtle

#if defined(WITH_HTTP)
import qualified Network.Connection      as Connection
import qualified Network.HTTP.Client     as HTTP
import qualified Network.HTTP.Client.TLS as HTTP
#if __GLASGOW_HASKELL__ >= 906
import Network.TLS             (Supported(..))
#endif
#endif


importDirectory :: FilePath
importDirectory = "./dhall-lang/tests/import"

getTests :: IO TestTree
getTests = do
    successTests <- Test.Util.discover (Turtle.chars <* "A.dhall") successTest (do
        path <- Turtle.lstree (importDirectory </> "success")

#if !defined(WITH_HTTP)
        -- HTTP is compiled out (`-f-with-http`); skip tests that need the
        -- local test server.
        "cors" `Test.Util.pathNotInfixOf` path
        "Remote" `Test.Util.pathNotInfixOf` path
        "header" `Test.Util.pathNotInfixOf` path
        "Header" `Test.Util.pathNotInfixOf` path
        "originHeaders" `Test.Util.pathNotInfixOf` path
        "customHeaders" `Test.Util.pathNotInfixOf` path
        "normalCachingOfProtected" `Test.Util.pathNotInfixOf` path
#endif

        return path )

    failureTests <- Test.Util.discover (Turtle.chars <* ".dhall") failureTest (do
        path <- Turtle.lstree (importDirectory </> "failure")

        let expectedSuccesses =
                [ importDirectory </> "failure/unit/DontRecoverCycle.dhall"
                , importDirectory </> "failure/unit/DontRecoverTypeError.dhall"
#if !defined(WITH_HTTP)
                , importDirectory </> "failure/originHeadersFromRemote.dhall"
#endif
                ]

        path `Test.Util.pathNotIn` expectedSuccesses
        "ENV.dhall" `Test.Util.pathNotSuffixOf` path

        return path )

    let testTree =
            Tasty.testGroup "import tests"
                [ successTests
                , failureTests
                , plainImportErrorTests
                , collectImportErrorTests
                , sharedImportEvaluationTests
                , customNormalizerEvaluatesInlinedTree
                , customNormalizerSharedTreeStillNormalizes
                , sharedImportRefsHaveBodies
                , sharedCacheReuseNormalizes
                , nestedLoadWithThenSharedNormalizes
                , urlHeadersThenCodeImportNormalizes
                , merkleHashRestoredOnCacheReuse
                , merkleHashRestoredOnRawCacheReuse
                , hashedImportIntegrityOnSharedPath
                , opportunisticFillWritesSemanticCache
                , resolveWithoutBodiesFillsSemanticCache
                , hashedImportKeepsBinderNames
                , hashedImportMissKeepsBinderNames
                , hashedImportMemoryHitKeepsBinderNames
                , hashedImportSemanticCacheHitUsesAlphaNames
                , alternativeTypecheckFollowsLoadedArm
                , alternativeArmsAreKeyedByFile
                , sharedEvaluationFlagIsRestored
                , illTypedNormalizeHelperReportsTypeError
                , compositionalTypeErrorIsImportFree
                , compositionalTypeErrorKeepsContextOrder
                , compositionalCheckerGivesUpBeforeLoad
                , defaultStatusRecordsSources
                , omittingImportSourcesLeavesResolutionUnchanged
                , invalidSubstitutionKeepsParseSource
                , chainedSubstitutionDoesNotTypecheckTwice
                , compositionalSubstitutionErrorKeepsParseSource
                , orderedSubstitutionDoesNotApplyTwice
                , graftedAlternativeIsResolved
                , postLoadHashUsesRetainedTwin
                , integrityHashHonorsExplicitNormalizer
                , unknownAlternativeDoesNotGuessFromCache
                , diamondSharingAcrossLoadPhases
                , substitutionIntroducesAlternative
                , orderedSubstitutionLeavesUnboundName
                , alreadyNormalizedIntegrityHashHonorsCustomNormalizer
                , postLoadHashWithoutBodiesUsesInlined
                , postLoadHashWithMissingBodyUsesInlined
                , customNormalizerIgnoresPoisonedTwin
                , opportunisticFillSeesSubstitutedFallback
                , compositionalSubstitutionAlternativeErrorKeepsParseSource
                , rootSubstitutionIntroducesAlternative
                , nestedSubstitutionIntroducesAlternative
                , nestedAlternativeDiskCacheHit
                , opportunisticFillSeesOrderedSubstitution
                , collectingCachedHoleInsideAlternative
                , sharedBodiesAreNoteFree
                , parsedInContextSubstitutionAlternativeErrorKeepsParseSource
                , substitutionAlternativeDiskCacheHit
                , noRemoteTests
                , logFlagsTests
                ]

    return testTree

successTest :: Text -> TestTree
successTest prefix = do
    let inputPath = Text.unpack (prefix <> "A.dhall")

    let expectedPath = Text.unpack (prefix <> "B.dhall")

    let directoryString = FilePath.takeDirectory inputPath

    let expectedFailures = []

    Test.Util.testCase prefix expectedFailures (do

        text <- Text.IO.readFile inputPath

        expectedText <- Text.IO.readFile expectedPath

        actualExpr <- Core.throws (Parser.exprFromText mempty text)

        expectedExpr <- Core.throws (Parser.exprFromText mempty expectedText)

        homeDirectory <- Directory.makeAbsolute (importDirectory </> "home")

        let originalCache = "dhall-lang/tests/import/cache"

        let status = importStatus directoryString

        let status' =
                status
                    { Import._reportWarning = \_ -> return ()
                    , Import._getHomeDirectory = pure homeDirectory
                    }

        let load =
                State.evalStateT
                    (importLoadWith actualExpr)
                    status'

        let usesCache = [ "hashFromCache"
                        , "unit/asLocation/Hash"
                        , "unit/IgnorePoisonedCache"
                        , "unit/DontCacheIfHash"
                        , "normalCachingOfProtected"
                        ]

        let endsIn path' =
                not (null (Turtle.match (Turtle.ends path') (Test.Util.toDhallPath prefix)))

        let buildNewCache = do
                tempdir <- Turtle.managed (Temp.withSystemTempDirectory "dhall-cache")
                Turtle.liftIO (Turtle.cptree originalCache tempdir)
                return tempdir

        let cacheSetup =
                if any endsIn usesCache
                    then do
                        cacheDir <- buildNewCache

                        let set = do
                                m <- Turtle.need "XDG_CACHE_HOME"

                                Turtle.export "XDG_CACHE_HOME" (Turtle.format Turtle.fp cacheDir)

                                return m

                        let reset Nothing = do
                                Turtle.unset "XDG_CACHE_HOME"
                            reset (Just x) = do
                                Turtle.export "XDG_CACHE_HOME" x

                        _ <- Turtle.managed (Exception.bracket set reset)
                        return ()
                else pure ()

        let setup = cacheSetup >> Test.Util.managedTestEnvironment prefix

        let resolve = Turtle.with setup (const load)

        let handler :: SomeException -> IO (Core.Expr Parser.Src Void)
            handler exception = Tasty.HUnit.assertFailure (show exception)

        actualResolved <- Exception.handle handler resolve

        expectedResolved <- Import.assertNoImports expectedExpr

        let actual = Core.normalize actualResolved :: Core.Expr Void Void

        let expected = Core.normalize expectedResolved :: Core.Expr Void Void

        let message =
                "The imported expression did not match the expected output"

        Tasty.HUnit.assertEqual message expected actual)

failureTest :: Text -> TestTree
failureTest prefix = do
    let path = prefix <> ".dhall"

    let pathString = Text.unpack path

    Tasty.HUnit.testCase pathString (do
        actualExpr <- do
          Core.throws (Parser.exprFromText mempty (Test.Util.toDhallPath path))

        homeDirectory <- Directory.makeAbsolute (importDirectory </> "home")

        let status =
                (importStatus ".")
                    { Import._getHomeDirectory = pure homeDirectory }

        let setup = Test.Util.managedTestEnvironment prefix

        let run = Exception.catch @SomeException
              (State.evalStateT (importLoadWith actualExpr) status >> return True)
              (\_ -> return False)

        succeeded <- Turtle.with setup (const run)

        if succeeded
            then fail "Import should have failed, but it succeeds"
            else return () )

-- | Use the real importer against `dhall-test-server` (localhost) whenever HTTP
-- is compiled in.  `Test.Util.loadWith` still mocks remotes when
-- `-f-network-tests` is set, which is only needed for non-import tests and for
-- Tutorial doctests that hit the public internet.
#if defined(WITH_HTTP)
importLoadWith :: Core.Expr Parser.Src Core.Import -> State.StateT Import.Status IO (Core.Expr Parser.Src Void)
importLoadWith = Import.loadWith

importStatus :: FilePath -> Import.Status
importStatus directoryString =
    Import.makeEmptyStatus
        testHttpManager
        (pure Import.envOriginHeaders)
        directoryString

testHttpManager :: IO Import.Manager
testHttpManager =
    HTTP.newManager
        (HTTP.mkManagerSettings testTlsSettings Nothing)
            { HTTP.managerResponseTimeout = HTTP.responseTimeoutMicro (120 * 1000 * 1000) }

testTlsSettings :: Connection.TLSSettings
testTlsSettings =
#if __GLASGOW_HASKELL__ >= 906
-- note: MIN_VERSION_crypton_connection is defined only if we are building with GHC 9.6 and later
#if MIN_VERSION_crypton_connection(0,4,0)
    let defaultSupported :: Supported
        defaultSupported = def
    in Connection.TLSSettingsSimple
        { Connection.settingDisableCertificateValidation = True
        , Connection.settingDisableSession = False
        , Connection.settingUseServerName = True
        , Connection.settingClientSupported = defaultSupported
        }
#else
    Connection.TLSSettingsSimple
        { Connection.settingDisableCertificateValidation = True
        , Connection.settingDisableSession = False
        , Connection.settingUseServerName = True
        }
#endif
#else
    Connection.TLSSettingsSimple
        { Connection.settingDisableCertificateValidation = True
        , Connection.settingDisableSession = False
        , Connection.settingUseServerName = True
        }
#endif
#else
importLoadWith :: Core.Expr Parser.Src Core.Import -> State.StateT Import.Status IO (Core.Expr Parser.Src Void)
importLoadWith = Test.Util.loadWith

importStatus :: FilePath -> Import.Status
importStatus = Import.emptyStatus
#endif

-- | A fold imported through two files is evaluated once, and the normal form
--   matches normalizing the fully inlined tree.  @site1@ projects away the
--   expensive field.
sharedImportEvaluationTests :: TestTree
sharedImportEvaluationTests =
    Tasty.HUnit.testCase "shared import evaluation matches inlined normalization" $
        Temp.withSystemTempDirectory "dhall-shared-import" $ \dir -> do
            let write name text = Text.IO.writeFile (dir </> name) text
            write "prelude.dhall" $ Text.unlines
                [ "let increment = \\(x : Natural) -> x + 1"
                , "let factor = 4"
                , "let expensive = Natural/fold factor Natural increment 0"
                , "let cheap = 1"
                , "in { increment, expensive, cheap }"
                ]
            write "site1.dhall"
                "let Prelude = ./prelude.dhall in Prelude.increment Prelude.cheap\n"
            write "site2.dhall"
                "let Prelude = ./prelude.dhall in Prelude.expensive\n"
            write "main.dhall"
                "{ used = ./site2.dhall, ignored = ./site1.dhall }\n"

            (site1Shared, site1Inlined) <- normalizePair dir "site1.dhall"
            site1Shared Tasty.HUnit.@?= site1Inlined
            site1Shared Tasty.HUnit.@?= Core.NaturalLit 2

            (mainShared, mainInlined) <- normalizePair dir "main.dhall"
            mainShared Tasty.HUnit.@?= mainInlined

-- | A custom normalizer is applied to the fully inlined tree.  Shared
--   evaluation does not consult it, so this result is the rewritten natural
--   at every use site.
customNormalizerEvaluatesInlinedTree :: TestTree
customNormalizerEvaluatesInlinedTree =
    Tasty.HUnit.testCase "custom normalizer evaluates the inlined tree" $
        Temp.withSystemTempDirectory "dhall-custom-normalizer" $ \dir -> do
            Text.IO.writeFile (dir </> "shared.dhall") "0\n"
            let normalizer (Core.NaturalLit 0) = Just (Core.NaturalLit 7)
                normalizer _ = Nothing
                settings =
                    Lens.set
                        Dhall.normalizer
                        (Just (Core.ReifiedNormalizer (pure . normalizer)))
                        (Lens.set Dhall.rootDirectory dir Dhall.defaultInputSettings)
            result <-
                Dhall.inputExprWithSettings
                    settings
                    "{ a = ./shared.dhall, b = ./shared.dhall }\n"
            let expected =
                    Core.RecordLit
                        ( Map.fromList
                            [ ("a", Core.makeRecordField (Core.NaturalLit 7))
                            , ("b", Core.makeRecordField (Core.NaturalLit 7))
                            ]
                        )
            Core.denote result Tasty.HUnit.@?= (expected :: Core.Expr Void Void)

-- | 'resolveSharedWithSettings' keeps import bodies even when a custom
--   normalizer is set, and 'normalizeLoaded' performs ordinary built-in
--   normalization of that shared tree.
customNormalizerSharedTreeStillNormalizes :: TestTree
customNormalizerSharedTreeStillNormalizes =
    Tasty.HUnit.testCase "custom normalizer leaves normalizeLoaded on the builtin path" $
        Temp.withSystemTempDirectory "dhall-custom-normalizer-shared" $ \dir -> do
            Text.IO.writeFile (dir </> "shared.dhall") "0\n"
            (resolved, shared, status) <- resolveShared dir
            let sharedNF = Core.denote (Import.normalizeLoaded status shared)
                builtinNF = Core.denote (Core.normalize resolved)
                expected =
                    Core.RecordLit
                        ( Map.fromList
                            [ ("a", Core.makeRecordField (Core.NaturalLit 0))
                            , ("b", Core.makeRecordField (Core.NaturalLit 0))
                            ]
                        )
            (sharedNF :: Core.Expr Void Void) Tasty.HUnit.@?= builtinNF
            sharedNF Tasty.HUnit.@?= (expected :: Core.Expr Void Void)

sharedImportRefsHaveBodies :: TestTree
sharedImportRefsHaveBodies =
    Tasty.HUnit.testCase "every shared ImportRef has a body" $
        Temp.withSystemTempDirectory "dhall-shared-bodies" $ \dir -> do
            Text.IO.writeFile (dir </> "shared.dhall") "0\n"
            (_, shared, status) <- resolveShared dir
            let refs = importRefs shared
            Tasty.HUnit.assertBool "shared tree has an import" (not (null refs))
            mapM_ (assertHasBody status) refs
  where
    assertHasBody status ref =
        Tasty.HUnit.assertBool "missing import body" $
            Map.member ref (Import._importBodies status)

    importRefs (Core.Embed ref) = [ref]
    importRefs expr = concatMap importRefs (Lens.toListOf Core.subExpressions expr)

-- | A later 'Status' that reuses '_cache' starts with empty '_importBodies'.
--   Shared evaluation of a cache hit must still restore a body.
sharedCacheReuseNormalizes :: TestTree
sharedCacheReuseNormalizes =
    Tasty.testGroup "shared cache reuse across Status values"
        [ Tasty.HUnit.testCase "normalizeLoaded succeeds after reusing _cache" $
            Temp.withSystemTempDirectory "dhall-cache-reuse" $ \dir -> do
                Text.IO.writeFile (dir </> "child.dhall") "1 + 1\n"
                firstParsed <-
                    Core.throws
                        (Parser.exprFromText "(test)" "{ a = ./child.dhall, b = ./child.dhall }\n")
                secondParsed <-
                    Core.throws
                        (Parser.exprFromText "(test)" "{ c = ./child.dhall }\n")
                let status0 =
                        (Import.emptyStatus dir)
                            { Import._semanticCacheMode = Import.IgnoreSemanticCache }
                ((_, firstTwin), firstStatus) <-
                    State.runStateT (Import.loadWithShared firstParsed) status0
                let reused =
                        (Import.emptyStatus dir)
                            { Import._semanticCacheMode = Import.IgnoreSemanticCache
                            , Import._cache = Import._cache firstStatus
                            , Import._importTypes = Import._importTypes firstStatus
                            , Import._graph = Import._graph firstStatus
                            }
                ((secondResolved, secondTwin), secondStatus) <-
                    State.runStateT (Import.loadWithShared secondParsed) reused
                let refs = importRefsOf secondTwin
                Tasty.HUnit.assertBool "second twin has an import" (not (null refs))
                mapM_ (assertHasBody secondStatus) refs
                freshNF <- freshSharedNF dir secondParsed
                let reusedNF =
                        Core.denote (Import.normalizeLoaded secondStatus secondTwin)
                            :: Core.Expr Void Void
                    firstNF =
                        Core.denote (Import.normalizeLoaded firstStatus firstTwin)
                            :: Core.Expr Void Void
                reusedNF Tasty.HUnit.@?= freshNF
                firstNF
                    Tasty.HUnit.@?= Core.RecordLit
                        ( Map.fromList
                            [ ("a", Core.makeRecordField (Core.NaturalLit 2))
                            , ("b", Core.makeRecordField (Core.NaturalLit 2))
                            ]
                        )
                checked <-
                    State.evalStateT
                        (Import.typecheckLoaded secondParsed secondResolved)
                        secondStatus
                case checked of
                    Right _ ->
                        pure ()
                    Left err ->
                        Tasty.HUnit.assertFailure (show err)
        ]
  where
    freshSharedNF dir parsed = do
        let status =
                (Import.emptyStatus dir)
                    { Import._semanticCacheMode = Import.IgnoreSemanticCache }
        ((_, twin), status') <-
            State.runStateT (Import.loadWithShared parsed) status
        pure
            ( Core.denote (Import.normalizeLoaded status' twin)
                :: Core.Expr Void Void
            )

    assertHasBody status ref =
        Tasty.HUnit.assertBool "missing import body" $
            Map.member ref (Import._importBodies status)

    importRefsOf (Core.Embed ref) = [ref]
    importRefsOf expr =
        concatMap importRefsOf (Lens.toListOf Core.subExpressions expr)

headersNormalForm :: FilePath -> IO (Core.Expr Void Void)
headersNormalForm dir = do
    text <- Text.IO.readFile (dir </> "headers.dhall")
    parsed <- Core.throws (Parser.exprFromText "headers.dhall" text)
    resolved <- Import.assertNoImports parsed
    pure (Core.denote (Core.normalize resolved))

-- | Nested 'loadWith' used to cache a file with no shared body.  A later
--   shared load of that file on the same 'Status' must still normalize.
nestedLoadWithThenSharedNormalizes :: TestTree
nestedLoadWithThenSharedNormalizes =
    Tasty.HUnit.testCase "loadWith then loadWithShared of the same file normalizes" $
        Temp.withSystemTempDirectory "dhall-nested-loadwith" $ \dir -> do
            Text.IO.writeFile
                (dir </> "headers.dhall")
                "[ { mapKey = \"User-Agent\", mapValue = \"Dhall\" } ]\n"
            headersParsed <-
                Core.throws (Parser.exprFromText "(test)" "./headers.dhall\n")
            sharedParsed <-
                Core.throws
                    (Parser.exprFromText "(test)" "{ h = ./headers.dhall }\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            status1 <-
                State.execStateT (Import.loadWith headersParsed) status0
            ((_, twin), status2) <-
                State.runStateT (Import.loadWithShared sharedParsed) status1
            expected <- headersNormalForm dir
            let nf =
                    Core.denote (Import.normalizeLoaded status2 twin)
                        :: Core.Expr Void Void
            nf
                Tasty.HUnit.@?= Core.RecordLit
                    (Map.fromList [ ("h", Core.makeRecordField expected) ])

-- | URL headers load the same file that a later code import uses.
urlHeadersThenCodeImportNormalizes :: TestTree
urlHeadersThenCodeImportNormalizes =
#if defined(WITH_HTTP)
    Tasty.testGroup "URL headers and a code import of the same file"
        [ headersThenCode
            "headers first"
            ( Text.unlines
                [ "let remote ="
                , "      https://localhost:18443/cors/NoCORS.dhall using ./headers.dhall"
                , "in  ./headers.dhall"
                ]
            )
        , headersThenCode
            "code import first"
            ( Text.unlines
                [ "let headers = ./headers.dhall"
                , "let remote ="
                , "      https://localhost:18443/cors/NoCORS.dhall using ./headers.dhall"
                , "in  headers"
                ]
            )
        ]
  where
    headersThenCode name code =
        Tasty.HUnit.testCase name $
            Temp.withSystemTempDirectory "dhall-url-headers" $ \dir -> do
                Text.IO.writeFile
                    (dir </> "headers.dhall")
                    "[ { mapKey = \"User-Agent\", mapValue = \"Dhall\" } ]\n"
                parsed <- Core.throws (Parser.exprFromText "(test)" code)
                let status =
                        (importStatus dir)
                            { Import._semanticCacheMode = Import.IgnoreSemanticCache }
                ((_, twin), status') <-
                    State.runStateT (Import.loadWithShared parsed) status
                expected <- headersNormalForm dir
                let nf =
                        Core.denote (Import.normalizeLoaded status' twin)
                            :: Core.Expr Void Void
                nf Tasty.HUnit.@?= expected
#else
    Tasty.HUnit.testCase "URL headers and a code import of the same file" $
        pure ()
#endif

-- | A parent whose children come from a copied memory cache should still hit
--   the semisemantic disk cache written by the first load.
merkleHashRestoredOnCacheReuse :: TestTree
merkleHashRestoredOnCacheReuse =
    Tasty.HUnit.testCase "memory-cache reuse restores the parent disk-cache key" $
        Temp.withSystemTempDirectory "dhall-merkle-cache" $ \cacheDir ->
            Temp.withSystemTempDirectory "dhall-merkle-src" $ \dir -> do
                originalCache <- lookupEnv "XDG_CACHE_HOME"
                Exception.bracket
                    (setEnv "XDG_CACHE_HOME" cacheDir)
                    (\_ ->
                        maybe
                            (unsetEnv "XDG_CACHE_HOME")
                            (setEnv "XDG_CACHE_HOME")
                            originalCache)
                    $ \_ -> do
                        Text.IO.writeFile (dir </> "child.dhall") "1 + 1\n"
                        Text.IO.writeFile (dir </> "parent.dhall") "./child.dhall\n"
                        parentParsed <-
                            Core.throws
                                (Parser.exprFromText "(test)" "./parent.dhall\n")
                        let status0 = Import.emptyStatus dir
                        (_, firstStatus) <-
                            State.runStateT
                                (Import.loadWithShared parentParsed)
                                status0
                        let cacheFiles dir' = do
                                let disk = dir' </> "dhall-haskell-v2"
                                exists <- Directory.doesDirectoryExist disk
                                if exists
                                    then Directory.listDirectory disk
                                    else pure []
                        filesAfterFirst <- cacheFiles cacheDir
                        Tasty.HUnit.assertBool
                            "first load should write a semisemantic cache entry"
                            (not (null filesAfterFirst))
                        -- Keep the child in memory, but drop the parent so the
                        -- reload has to rebuild the parent's disk-cache key.
                        let withoutParent =
                                Map.fromList
                                    [ (chained, sem)
                                    | (chained, sem) <-
                                        Map.toList (Import._cache firstStatus)
                                    , let Import.Chained imp = chained
                                    , not
                                        ( "parent.dhall"
                                            `Text.isInfixOf` Import.prettyImport imp
                                        )
                                    ]
                            reused =
                                (Import.emptyStatus dir)
                                    { Import._cache = withoutParent
                                    , Import._importTypes = Import._importTypes firstStatus
                                    , Import._graph = Import._graph firstStatus
                                    }
                        _ <-
                            State.runStateT
                                (Import.loadWithShared parentParsed)
                                reused
                        filesAfterReuse <- cacheFiles cacheDir
                        List.sort filesAfterReuse
                            Tasty.HUnit.@?= List.sort filesAfterFirst

-- | Restored edge hashes must also cover raw imports, not only Code.
merkleHashRestoredOnRawCacheReuse :: TestTree
merkleHashRestoredOnRawCacheReuse =
    Tasty.HUnit.testCase "memory-cache reuse restores a raw import disk-cache key" $
        Temp.withSystemTempDirectory "dhall-merkle-raw-cache" $ \cacheDir ->
            Temp.withSystemTempDirectory "dhall-merkle-raw-src" $ \dir -> do
                originalCache <- lookupEnv "XDG_CACHE_HOME"
                Exception.bracket
                    (setEnv "XDG_CACHE_HOME" cacheDir)
                    (\_ ->
                        maybe
                            (unsetEnv "XDG_CACHE_HOME")
                            (setEnv "XDG_CACHE_HOME")
                            originalCache)
                    $ \_ -> do
                        ByteString.Char8.writeFile (dir </> "note.txt") "abc"
                        Text.IO.writeFile
                            (dir </> "parent.dhall")
                            "{ x = ./note.txt as Text }\n"
                        parentParsed <-
                            Core.throws
                                (Parser.exprFromText "(test)" "./parent.dhall\n")
                        let status0 = Import.emptyStatus dir
                        (_, firstStatus) <-
                            State.runStateT
                                (Import.loadWithShared parentParsed)
                                status0
                        let cacheFiles dir' = do
                                let disk = dir' </> "dhall-haskell-v2"
                                exists <- Directory.doesDirectoryExist disk
                                if exists
                                    then Directory.listDirectory disk
                                    else pure []
                        filesAfterFirst <- cacheFiles cacheDir
                        Tasty.HUnit.assertBool
                            "first raw-parent load should write a semisemantic cache entry"
                            (not (null filesAfterFirst))
                        let withoutParent =
                                Map.fromList
                                    [ (chained, sem)
                                    | (chained, sem) <-
                                        Map.toList (Import._cache firstStatus)
                                    , let Import.Chained imp = chained
                                    , not
                                        ( "parent.dhall"
                                            `Text.isInfixOf` Import.prettyImport imp
                                        )
                                    ]
                            reused =
                                (Import.emptyStatus dir)
                                    { Import._cache = withoutParent
                                    , Import._importTypes = Import._importTypes firstStatus
                                    , Import._graph = Import._graph firstStatus
                                    }
                        _ <-
                            State.runStateT
                                (Import.loadWithShared parentParsed)
                                reused
                        filesAfterReuse <- cacheFiles cacheDir
                        List.sort filesAfterReuse
                            Tasty.HUnit.@?= List.sort filesAfterFirst

-- | A hashed import still accepts a correct hash and rejects a wrong one.
--   After a successful check, the shared body is the normal form.
hashedImportIntegrityOnSharedPath :: TestTree
hashedImportIntegrityOnSharedPath =
    Tasty.HUnit.testCase "hashed import integrity on the shared path" $
        Temp.withSystemTempDirectory "dhall-hashed-shared" $ \dir -> do
            Text.IO.writeFile (dir </> "child.dhall") "1 + 2\n"
            childParsed <-
                Core.throws (Parser.exprFromText "(test)" "./child.dhall\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            ((_, childTwin), childStatus) <-
                State.runStateT (Import.loadWithShared childParsed) status0
            let childNF =
                    Core.alphaNormalize
                        ( Core.denote (Import.normalizeLoaded childStatus childTwin)
                            :: Core.Expr Void Void
                        )
                hashText = Import.hashExpressionToCode childNF
            correctParsed <-
                Core.throws
                    ( Parser.exprFromText
                        "(test)"
                        ("./child.dhall " <> hashText <> "\n")
                    )
            ((_, correctTwin), correctStatus) <-
                State.runStateT (Import.loadWithShared correctParsed) status0
            let correctNF =
                    Core.denote (Import.normalizeLoaded correctStatus correctTwin)
                        :: Core.Expr Void Void
            correctNF Tasty.HUnit.@?= Core.NaturalLit 3
            let refs = Map.elems (Import._importRefs correctStatus)
            Tasty.HUnit.assertBool "hashed import has a shared reference" (not (null refs))
            for_ refs $ \ref ->
                case Map.lookup ref (Import._importBodies correctStatus) of
                    Nothing ->
                        Tasty.HUnit.assertFailure "hashed import is missing a shared body"
                    Just body ->
                        Core.denote body
                            Tasty.HUnit.@?= (Core.NaturalLit 3 :: Core.Expr Void Import.ImportRef)
            wrongParsed <-
                Core.throws
                    ( Parser.exprFromText
                        "(test)"
                        "./child.dhall sha256:0000000000000000000000000000000000000000000000000000000000000000\n"
                    )
            wrong <-
                Exception.try
                    ( State.runStateT (Import.loadWithShared wrongParsed) status0
                    ) :: IO (Either SomeException ((Core.Expr Parser.Src Void, Core.Expr Parser.Src Import.ImportRef), Import.Status))
            case wrong of
                Left _ ->
                    pure ()
                Right _ ->
                    Tasty.HUnit.assertFailure "wrong integrity hash should fail"

-- | A matching @?@ fallback still fills the semantic cache, and a later
--   hashed load succeeds from that cache.
opportunisticFillWritesSemanticCache :: TestTree
opportunisticFillWritesSemanticCache =
    Tasty.HUnit.testCase "opportunistic ? fill writes the semantic cache" $
        Temp.withSystemTempDirectory "dhall-fill-cache" $ \cacheDir ->
            Temp.withSystemTempDirectory "dhall-fill-src" $ \dir -> do
                originalCache <- lookupEnv "XDG_CACHE_HOME"
                Exception.bracket
                    (setEnv "XDG_CACHE_HOME" cacheDir)
                    (\_ ->
                        maybe
                            (unsetEnv "XDG_CACHE_HOME")
                            (setEnv "XDG_CACHE_HOME")
                            originalCache)
                    $ \_ -> do
                        Text.IO.writeFile (dir </> "fallback.dhall") "1 + 2\n"
                        fallbackParsed <-
                            Core.throws
                                (Parser.exprFromText "(test)" "./fallback.dhall\n")
                        let status0 = Import.emptyStatus dir
                        ((_, fallbackTwin), fallbackStatus) <-
                            State.runStateT
                                (Import.loadWithShared fallbackParsed)
                                status0
                        let fallbackNF =
                                Core.alphaNormalize
                                    ( Core.denote
                                        (Import.normalizeLoaded fallbackStatus fallbackTwin)
                                        :: Core.Expr Void Void
                                    )
                            hashText = Import.hashExpressionToCode fallbackNF
                            cacheFile =
                                cacheDir
                                    </> "dhall"
                                    </> ( "1220"
                                            <> show (Import.hashExpression fallbackNF)
                                        )
                        fillParsed <-
                            Core.throws
                                ( Parser.exprFromText
                                    "(test)"
                                    ( "missing "
                                        <> hashText
                                        <> " ? ./fallback.dhall\n"
                                    )
                                )
                        _ <-
                            State.runStateT
                                (Import.loadWithShared fillParsed)
                                status0
                        cached <- Directory.doesFileExist cacheFile
                        Tasty.HUnit.assertBool
                            "matching fallback should write the semantic cache"
                            cached
                        hashedParsed <-
                            Core.throws
                                ( Parser.exprFromText
                                    "(test)"
                                    ("missing " <> hashText <> "\n")
                                )
                        ((hashedResolved, hashedTwin), hashedStatus) <-
                            State.runStateT
                                (Import.loadWithShared hashedParsed)
                                (Import.emptyStatus dir)
                        let hashedNF =
                                Core.denote
                                    (Import.normalizeLoaded hashedStatus hashedTwin)
                                    :: Core.Expr Void Void
                        hashedNF Tasty.HUnit.@?= Core.NaturalLit 3
                        Core.denote hashedResolved
                            Tasty.HUnit.@?= (Core.NaturalLit 3 :: Core.Expr Void Void)

-- | 'Dhall.resolveWithSettings' drops shared bodies.  A matching @?@
--   fallback must still fill the semantic cache instead of crashing.
resolveWithoutBodiesFillsSemanticCache :: TestTree
resolveWithoutBodiesFillsSemanticCache =
    Tasty.HUnit.testCase "resolveWithSettings fills a matching ? cache" $
        Temp.withSystemTempDirectory "dhall-fill-nobody" $ \cacheDir ->
            Temp.withSystemTempDirectory "dhall-fill-nobody-src" $ \dir -> do
                originalCache <- lookupEnv "XDG_CACHE_HOME"
                Exception.bracket
                    (setEnv "XDG_CACHE_HOME" cacheDir)
                    (\_ ->
                        maybe
                            (unsetEnv "XDG_CACHE_HOME")
                            (setEnv "XDG_CACHE_HOME")
                            originalCache)
                    $ \_ -> do
                        Text.IO.writeFile (dir </> "p.dhall") "True\n"
                        pParsed <-
                            Core.throws (Parser.exprFromText "(test)" "./p.dhall\n")
                        let status0 = Import.emptyStatus dir
                        ((_, pTwin), pStatus) <-
                            State.runStateT (Import.loadWithShared pParsed) status0
                        let pNF =
                                Core.alphaNormalize
                                    ( Core.denote (Import.normalizeLoaded pStatus pTwin)
                                        :: Core.Expr Void Void
                                    )
                            hashText = Import.hashExpressionToCode pNF
                            cacheFile =
                                cacheDir
                                    </> "dhall"
                                    </> ("1220" <> show (Import.hashExpression pNF))
                            settings =
                                Lens.set Dhall.rootDirectory dir Dhall.defaultInputSettings
                        parsed <-
                            Core.throws
                                ( Parser.exprFromText
                                    "(test)"
                                    ("missing " <> hashText <> " ? ./p.dhall\n")
                                )
                        resolved <- Dhall.resolveWithSettings settings parsed
                        Core.denote resolved
                            Tasty.HUnit.@?= (Core.BoolLit True :: Core.Expr Void Void)
                        cached <- Directory.doesFileExist cacheFile
                        Tasty.HUnit.assertBool
                            "resolveWithSettings should write the semantic cache"
                            cached
                        Directory.removeFile cacheFile
                        (resolved', typed) <-
                            Dhall.resolveAndTypecheckWithSettings settings parsed
                        Core.denote resolved'
                            Tasty.HUnit.@?= (Core.BoolLit True :: Core.Expr Void Void)
                        case typed of
                            Right _ ->
                                pure ()
                            Left err ->
                                Tasty.HUnit.assertFailure (show err)
                        cachedAgain <- Directory.doesFileExist cacheFile
                        Tasty.HUnit.assertBool
                            "resolveAndTypecheckWithSettings should write the semantic cache"
                            cachedAgain

-- | A hashed import keeps the binder names of the resolved normal form on a
--   semantic-cache miss.  A later load hits that cache and sees the
--   alpha-normalized names stored there.
hashedImportKeepsBinderNames :: TestTree
hashedImportKeepsBinderNames =
    Tasty.HUnit.testCase "hashed import keeps binder names" $
        withHashedIdImport $ \dir hashedParsed -> do
            inlinedMiss <-
                Import.loadRelativeTo dir Import.UseSemanticCache hashedParsed
            binderName inlinedMiss Tasty.HUnit.@?= ("foo" :: Text)
            ((sharedResolved, sharedTwin), sharedStatus) <-
                State.runStateT
                    (Import.loadWithShared hashedParsed)
                    (Import.emptyStatus dir)
            binderName sharedResolved Tasty.HUnit.@?= ("_" :: Text)
            binderName (Import.normalizeLoaded sharedStatus sharedTwin)
                Tasty.HUnit.@?= ("_" :: Text)
            inlinedHit <-
                Import.loadRelativeTo dir Import.UseSemanticCache hashedParsed
            binderName inlinedHit Tasty.HUnit.@?= ("_" :: Text)
            ((hitResolved, hitTwin), hitStatus) <-
                State.runStateT
                    (Import.loadWithShared hashedParsed)
                    (Import.emptyStatus dir)
            binderName hitResolved Tasty.HUnit.@?= ("_" :: Text)
            binderName (Import.normalizeLoaded hitStatus hitTwin)
                Tasty.HUnit.@?= ("_" :: Text)

-- | With the semantic cache ignored, both load paths keep the original
--   binder names, and the integrity hash is still accepted.
hashedImportMissKeepsBinderNames :: TestTree
hashedImportMissKeepsBinderNames =
    Tasty.HUnit.testCase "hashed import miss keeps binder names" $
        withHashedIdImport $ \dir hashedParsed -> do
            inlinedMiss <-
                Import.loadRelativeTo dir Import.IgnoreSemanticCache hashedParsed
            binderName inlinedMiss Tasty.HUnit.@?= ("foo" :: Text)
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            ((sharedResolved, sharedTwin), sharedStatus) <-
                State.runStateT (Import.loadWithShared hashedParsed) status0
            binderName sharedResolved Tasty.HUnit.@?= ("foo" :: Text)
            binderName (Import.normalizeLoaded sharedStatus sharedTwin)
                Tasty.HUnit.@?= ("foo" :: Text)

-- | Reloading a hashed import on the same 'Status' is an in-memory hit and
--   still keeps the original binder names.
hashedImportMemoryHitKeepsBinderNames :: TestTree
hashedImportMemoryHitKeepsBinderNames =
    Tasty.HUnit.testCase "hashed import memory hit keeps binder names" $
        withHashedIdImport $ \dir hashedParsed -> do
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            ((_, _), status1) <-
                State.runStateT (Import.loadWithShared hashedParsed) status0
            ((hitResolved, hitTwin), hitStatus) <-
                State.runStateT (Import.loadWithShared hashedParsed) status1
            binderName hitResolved Tasty.HUnit.@?= ("foo" :: Text)
            binderName (Import.normalizeLoaded hitStatus hitTwin)
                Tasty.HUnit.@?= ("foo" :: Text)

-- | A semantic-cache hit returns the alpha-beta-normal form stored on disk.
hashedImportSemanticCacheHitUsesAlphaNames :: TestTree
hashedImportSemanticCacheHitUsesAlphaNames =
    Tasty.HUnit.testCase "hashed import semantic cache hit uses alpha names" $
        withHashedIdImport $ \dir hashedParsed -> do
            _ <- Import.loadRelativeTo dir Import.UseSemanticCache hashedParsed
            inlinedHit <-
                Import.loadRelativeTo dir Import.UseSemanticCache hashedParsed
            binderName inlinedHit Tasty.HUnit.@?= ("_" :: Text)
            ((sharedResolved, sharedTwin), sharedStatus) <-
                State.runStateT
                    (Import.loadWithShared hashedParsed)
                    (Import.emptyStatus dir)
            binderName sharedResolved Tasty.HUnit.@?= ("_" :: Text)
            binderName (Import.normalizeLoaded sharedStatus sharedTwin)
                Tasty.HUnit.@?= ("_" :: Text)

-- | Load @\\(foo : Bool) -> let y = foo in y@ through a matching integrity
--   hash, with a private semantic-cache directory.
withHashedIdImport
    :: (FilePath -> Core.Expr Parser.Src Core.Import -> IO ()) -> IO ()
withHashedIdImport action =
    Temp.withSystemTempDirectory "dhall-hashed-names" $ \cacheDir ->
        Temp.withSystemTempDirectory "dhall-hashed-names-src" $ \dir -> do
            originalCache <- lookupEnv "XDG_CACHE_HOME"
            Exception.bracket
                (setEnv "XDG_CACHE_HOME" cacheDir)
                ( \_ ->
                    maybe
                        (unsetEnv "XDG_CACHE_HOME")
                        (setEnv "XDG_CACHE_HOME")
                        originalCache
                )
                $ \_ -> do
                    Text.IO.writeFile
                        (dir </> "id.dhall")
                        "\\(foo : Bool) -> let y = foo in y\n"
                    childParsed <-
                        Core.throws (Parser.exprFromText "(test)" "./id.dhall\n")
                    let status0 = Import.emptyStatus dir
                    ((_, childTwin), childStatus) <-
                        State.runStateT (Import.loadWithShared childParsed) status0
                    let childNF =
                            Core.alphaNormalize
                                ( Core.denote
                                    (Import.normalizeLoaded childStatus childTwin)
                                    :: Core.Expr Void Void
                                )
                        hashText = Import.hashExpressionToCode childNF
                    hashedParsed <-
                        Core.throws
                            ( Parser.exprFromText
                                "(test)"
                                ("./id.dhall " <> hashText <> "\n")
                            )
                    action dir hashedParsed

binderName :: Core.Expr s Void -> Text
binderName expr =
    case Core.denote expr of
        Core.Lam _ binding _ ->
            Core.functionBindingVariable binding
        _ ->
            error "expected a lambda"

-- | Type-checking a @?@ expression follows the arm that resolution kept.
--   A left arm that later appears in '_cache' must not change that choice.
alternativeTypecheckFollowsLoadedArm :: TestTree
alternativeTypecheckFollowsLoadedArm =
    Tasty.testGroup "? type-checking follows the loaded arm"
        [ Tasty.HUnit.testCase "missing ? ./ok.dhall still type-checks" $
            Temp.withSystemTempDirectory "dhall-alt-right" $ \dir -> do
                Text.IO.writeFile (dir </> "ok.dhall") "1\n"
                parsed <-
                    Core.throws
                        (Parser.exprFromText "(test)" "missing ? ./ok.dhall\n")
                let status0 =
                        (Import.emptyStatus dir)
                            { Import._semanticCacheMode = Import.IgnoreSemanticCache }
                ((resolved, _), status') <-
                    State.runStateT (Import.loadWithShared parsed) status0
                checked <-
                    State.evalStateT (Import.typecheckLoaded parsed resolved) status'
                case checked of
                    Right typ ->
                        Core.denote typ
                            Tasty.HUnit.@?= (Core.Natural :: Core.Expr Void Void)
                    Left err ->
                        Tasty.HUnit.assertFailure (show err)
        , Tasty.HUnit.testCase "./ok.dhall ? missing still type-checks" $
            Temp.withSystemTempDirectory "dhall-alt-left" $ \dir -> do
                Text.IO.writeFile (dir </> "ok.dhall") "1\n"
                parsed <-
                    Core.throws
                        (Parser.exprFromText "(test)" "./ok.dhall ? missing\n")
                let status0 =
                        (Import.emptyStatus dir)
                            { Import._semanticCacheMode = Import.IgnoreSemanticCache }
                ((resolved, _), status') <-
                    State.runStateT (Import.loadWithShared parsed) status0
                checked <-
                    State.evalStateT (Import.typecheckLoaded parsed resolved) status'
                case checked of
                    Right typ ->
                        Core.denote typ
                            Tasty.HUnit.@?= (Core.Natural :: Core.Expr Void Void)
                    Left err ->
                        Tasty.HUnit.assertFailure (show err)
        , Tasty.HUnit.testCase "later cache fill does not switch the kept arm" $
            Temp.withSystemTempDirectory "dhall-alt-later" $ \dir -> do
                Text.IO.writeFile (dir </> "right.dhall") "1\n"
                parsed <-
                    Core.throws
                        ( Parser.exprFromText
                            "(test)"
                            "./left.dhall ? ./right.dhall\n"
                        )
                let status0 =
                        (Import.emptyStatus dir)
                            { Import._semanticCacheMode = Import.IgnoreSemanticCache }
                ((resolved, _), status1) <-
                    State.runStateT (Import.loadWithShared parsed) status0
                Core.denote resolved
                    Tasty.HUnit.@?= (Core.NaturalLit 1 :: Core.Expr Void Void)
                Text.IO.writeFile (dir </> "left.dhall") "True\n"
                leftParsed <-
                    Core.throws (Parser.exprFromText "(test)" "./left.dhall\n")
                (_, status2) <-
                    State.runStateT (Import.loadWithShared leftParsed) status1
                checked <-
                    State.evalStateT (Import.typecheckLoaded parsed resolved) status2
                case checked of
                    Right typ ->
                        Core.denote typ
                            Tasty.HUnit.@?= (Core.Natural :: Core.Expr Void Void)
                    Left err ->
                        Tasty.HUnit.assertFailure (show err)
        ]

-- | Two files can contain the same @?@ text at the same span.  Each file
--   keeps its own arm.
alternativeArmsAreKeyedByFile :: TestTree
alternativeArmsAreKeyedByFile =
    Tasty.testGroup "? arms are keyed by file"
        [ Tasty.HUnit.testCase "identical ? text in two files keeps each arm" $
            Temp.withSystemTempDirectory "dhall-alt-files" $ \dir -> do
                Directory.createDirectory (dir </> "left")
                Directory.createDirectory (dir </> "right")
                let altText = "./val.dhall ? ./fallback.dhall\n"
                Text.IO.writeFile (dir </> "left" </> "expr.dhall") altText
                Text.IO.writeFile (dir </> "right" </> "expr.dhall") altText
                Text.IO.writeFile (dir </> "left" </> "val.dhall") "1\n"
                Text.IO.writeFile (dir </> "left" </> "fallback.dhall") "True\n"
                Text.IO.writeFile (dir </> "right" </> "fallback.dhall") "True\n"
                leftParsed <-
                    Core.throws
                        (Parser.exprFromText "(test)" "./left/expr.dhall\n")
                rightParsed <-
                    Core.throws
                        (Parser.exprFromText "(test)" "./right/expr.dhall\n")
                let status0 =
                        (Import.emptyStatus dir)
                            { Import._semanticCacheMode = Import.IgnoreSemanticCache }
                ((leftResolved, _), status1) <-
                    State.runStateT (Import.loadWithShared leftParsed) status0
                ((rightResolved, _), status2) <-
                    State.runStateT (Import.loadWithShared rightParsed) status1
                leftChecked <-
                    State.evalStateT
                        (Import.typecheckLoaded leftParsed leftResolved)
                        status2
                rightChecked <-
                    State.evalStateT
                        (Import.typecheckLoaded rightParsed rightResolved)
                        status2
                case leftChecked of
                    Right typ ->
                        Core.denote typ
                            Tasty.HUnit.@?= (Core.Natural :: Core.Expr Void Void)
                    Left err ->
                        Tasty.HUnit.assertFailure (show err)
                case rightChecked of
                    Right typ ->
                        Core.denote typ
                            Tasty.HUnit.@?= (Core.Bool :: Core.Expr Void Void)
                    Left err ->
                        Tasty.HUnit.assertFailure (show err)
#if defined(WITH_HTTP)
        , Tasty.HUnit.testCase "header load does not steal a user ? record" $
            Temp.withSystemTempDirectory "dhall-alt-headers" $ \dir -> do
                Text.IO.writeFile
                    (dir </> "headers.dhall")
                    "[ { mapKey = \"User-Agent\", mapValue = \"Dhall\" } ]\n"
                Text.IO.writeFile (dir </> "ok.dhall") "1\n"
                parsed <-
                    Core.throws
                        ( Parser.exprFromText
                            "(test)"
                            ( Text.unlines
                                [ "let remote ="
                                , "      https://localhost:18443/cors/NoCORS.dhall using ./headers.dhall"
                                , "in  missing ? ./ok.dhall"
                                ]
                            )
                        )
                let status =
                        (importStatus dir)
                            { Import._semanticCacheMode = Import.IgnoreSemanticCache }
                ((resolved, _), status') <-
                    State.runStateT (Import.loadWithShared parsed) status
                checked <-
                    State.evalStateT (Import.typecheckLoaded parsed resolved) status'
                case checked of
                    Right _ ->
                        pure ()
                    Left err ->
                        Tasty.HUnit.assertFailure (show err)
#endif
        ]

-- | 'loadWithShared' and 'loadWith' restore '_sharedEvaluation'.
sharedEvaluationFlagIsRestored :: TestTree
sharedEvaluationFlagIsRestored =
    Tasty.HUnit.testCase "loadWithShared restores _sharedEvaluation" $
        Temp.withSystemTempDirectory "dhall-shared-flag" $ \dir -> do
            Text.IO.writeFile (dir </> "child.dhall") "1\n"
            parsed <- Core.throws (Parser.exprFromText "(test)" "./child.dhall\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            Tasty.HUnit.assertBool
                "empty status starts with shared evaluation off"
                (not (Import._sharedEvaluation status0))
            (_, status1) <-
                State.runStateT (Import.loadWithShared parsed) status0
            Tasty.HUnit.assertBool
                "loadWithShared restores the previous flag"
                (not (Import._sharedEvaluation status1))
            status2 <- State.execStateT (Import.loadWith parsed) status1
            Tasty.HUnit.assertBool
                "loadWith restores the previous flag"
                (not (Import._sharedEvaluation status2))

-- | An ill-typed expression that would not terminate is reported as a type
--   error instead of being normalized first.
illTypedNormalizeHelperReportsTypeError :: TestTree
illTypedNormalizeHelperReportsTypeError =
    Tasty.HUnit.testCase "normalize helper reports a type error before normalizing" $ do
        parsed <-
            Core.throws
                ( Parser.exprFromText
                    "(test)"
                    "let f = \\(x : Natural) -> x x in f f\n"
                )
        outcome <-
            timeout
                5000000
                ( Import.loadRelativeToTypecheckAndNormalize
                    "."
                    Import.IgnoreSemanticCache
                    parsed
                )
        case outcome of
            Nothing ->
                Tasty.HUnit.assertFailure
                    "type error should be reported without normalizing"
            Just (_, Left _) ->
                pure ()
            Just (_, Right _) ->
                Tasty.HUnit.assertFailure "ill-typed expression should not type-check"

-- | A compositional type error should come back import-free, so the caller
--   does not have to re-check the inlined tree just to print the error.
compositionalTypeErrorIsImportFree :: TestTree
compositionalTypeErrorIsImportFree =
    Tasty.HUnit.testCase "compositional type error is import-free" $
        Temp.withSystemTempDirectory "dhall-compositional-error" $ \dir -> do
            Text.IO.writeFile (dir </> "child.dhall") "1\n"
            parsed <-
                Core.throws
                    (Parser.exprFromText "(test)" "./child.dhall : Bool\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            (_, status') <-
                State.runStateT (Import.loadWithShared parsed) status0
            checked <-
                State.evalStateT
                    (Import.typecheckWithAlreadyCheckedImports Context.empty parsed)
                    status'
            case checked of
                Just (Left err) -> do
                    -- The source listing still quotes the parent text, which
                    -- mentions the import.  The grafted expression is the
                    -- child's value.
                    Core.denote (TypeCheck.current err)
                        Tasty.HUnit.@?=
                            ( Core.Annot (Core.NaturalLit 1) Core.Bool
                                :: Core.Expr Void Void
                            )
                    Tasty.HUnit.assertBool (show err) $
                        "Natural" `List.isInfixOf` show err
                Just (Right _) ->
                    Tasty.HUnit.assertFailure
                        "ill-typed parent should not succeed"
                Nothing ->
                    Tasty.HUnit.assertFailure
                        "compositional checker should report the type error"

-- | Grafting a type error must keep the latest binding first.
compositionalTypeErrorKeepsContextOrder :: TestTree
compositionalTypeErrorKeepsContextOrder =
    Tasty.HUnit.testCase "compositional type error keeps context order" $
        Temp.withSystemTempDirectory "dhall-compositional-context" $ \dir -> do
            Text.IO.writeFile (dir </> "child.dhall") "1\n"
            parsed <-
                Core.throws
                    ( Parser.exprFromText
                        "(test)"
                        "let n = ./child.dhall in let b = True in b + n\n"
                    )
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            (_, status') <-
                State.runStateT (Import.loadWithShared parsed) status0
            checked <-
                State.evalStateT
                    (Import.typecheckWithAlreadyCheckedImports Context.empty parsed)
                    status'
            case checked of
                Just (Left err) ->
                    fmap fst (Context.toList (TypeCheck.context err))
                        Tasty.HUnit.@?= [ "b", "n" ]
                Just (Right _) ->
                    Tasty.HUnit.assertFailure
                        "ill-typed let should not succeed"
                Nothing ->
                    Tasty.HUnit.assertFailure
                        "compositional checker should report the type error"

-- | Before the child is loaded, the compositional checker cannot run.
compositionalCheckerGivesUpBeforeLoad :: TestTree
compositionalCheckerGivesUpBeforeLoad =
    Tasty.HUnit.testCase "compositional checker gives up before the child is loaded" $
        Temp.withSystemTempDirectory "dhall-compositional-unloaded" $ \dir -> do
            Text.IO.writeFile (dir </> "child.dhall") "1\n"
            parsed <-
                Core.throws
                    (Parser.exprFromText "(test)" "./child.dhall : Bool\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            checked <-
                State.evalStateT
                    (Import.typecheckWithAlreadyCheckedImports Context.empty parsed)
                    status0
            case checked of
                Nothing ->
                    pure ()
                Just _ ->
                    Tasty.HUnit.assertFailure
                        "compositional checker should give up before load"

defaultStatusRecordsSources :: TestTree
defaultStatusRecordsSources =
    Tasty.HUnit.testCase "the default status records import sources" $
        Temp.withSystemTempDirectory "dhall-import-sources" $ \dir -> do
            Text.IO.writeFile (dir </> "shared.dhall") "0\n"
            parsed <- sharedExpr
            let settings = Lens.set Dhall.rootDirectory dir Dhall.defaultInputSettings
            (_, status) <- Dhall.resolveAndStatusWithSettings settings parsed
            Tasty.HUnit.assertBool "import sources are empty" $
                not (null (Map.keys (Import._importSources status)))

omittingImportSourcesLeavesResolutionUnchanged :: TestTree
omittingImportSourcesLeavesResolutionUnchanged =
    Tasty.HUnit.testCase "dropping import sources does not change resolution" $
        Temp.withSystemTempDirectory "dhall-omit-sources" $ \dir -> do
            Text.IO.writeFile (dir </> "shared.dhall") "0\n"
            parsed <- sharedExpr
            (kept, keptStatus) <- loadSources dir parsed True
            (dropped, droppedStatus) <- loadSources dir parsed False
            (Core.denote kept :: Core.Expr Void Void) Tasty.HUnit.@?= Core.denote dropped
            Tasty.HUnit.assertBool "sources were not recorded" $
                not (null (Map.keys (Import._importSources keptStatus)))
            null (Map.keys (Import._importSources droppedStatus))
                Tasty.HUnit.@?= True

            missing <- Core.throws (Parser.exprFromText "(test)" "./missing.dhall\n")
            keptError <- Exception.try @SomeException (evalMissing dir missing True)
            droppedError <- Exception.try @SomeException (evalMissing dir missing False)
            case (keptError, droppedError) of
                (Left left, Left right) ->
                    show left Tasty.HUnit.@?= show right
                _ ->
                    Tasty.HUnit.assertFailure "missing import should fail"
  where
    loadSources dir parsed keep = do
        let status =
                (Import.emptyStatus dir)
                    { Import._keepImportSources = keep
                    , Import._semanticCacheMode = Import.IgnoreSemanticCache
                    }
        State.runStateT (Import.loadWith parsed) status

    evalMissing dir parsed keep =
        State.evalStateT (Import.loadWith parsed) $
            (Import.emptyStatus dir)
                { Import._keepImportSources = keep
                , Import._semanticCacheMode = Import.IgnoreSemanticCache
                }

invalidSubstitutionKeepsParseSource :: TestTree
invalidSubstitutionKeepsParseSource =
    Tasty.HUnit.testCase "an invalid substitution keeps its parse source" $
        Temp.withSystemTempDirectory "dhall-substitution-source" $ \dir -> do
            Text.IO.writeFile (dir </> "child.dhall") "Bad\n"
            bad <- Import.assertNoImports =<<
                Core.throws (Parser.exprFromText "(substitution)" "1 : Bool\n")
            let settings =
                    Lens.set
                        Dhall.substitutions
                        (Map.fromList [("Bad", bad)])
                        (Lens.set Dhall.rootDirectory dir Dhall.defaultInputSettings)
            result <- Exception.try @SomeException $
                Dhall.inputExprWithSettings settings "./child.dhall\n"
            case result of
                Right _ ->
                    Tasty.HUnit.assertFailure "expected a type error"
                Left err ->
                    Tasty.HUnit.assertBool (show err) $
                        "(substitution)" `List.isInfixOf` show err

-- | Substitution chaining is forward-only, so a second pass must not turn
--   an unbound name into a successful type-check.
chainedSubstitutionDoesNotTypecheckTwice :: TestTree
chainedSubstitutionDoesNotTypecheckTwice =
    Tasty.HUnit.testCase "a chained substitution is not applied twice" $ do
        true <-
            Import.assertNoImports
                =<< Core.throws (Parser.exprFromText "(substitution)" "True\n")
        let settings =
                Lens.set
                    Dhall.substitutions
                    (Map.fromList [("B", true), ("A", Core.Var "B")])
                    Dhall.defaultInputSettings
        result <-
            Exception.try @SomeException $
                Dhall.inputExprWithSettings settings "A"
        case result of
            Right expr ->
                Tasty.HUnit.assertFailure
                    ("expected an unbound variable, got " <> show expr)
            Left err ->
                Tasty.HUnit.assertBool (show err) $
                    "Unbound variable" `List.isInfixOf` show err
                    && "B" `List.isInfixOf` show err

-- | The compositional checker itself keeps a substitution parse source,
--   including when the language server calls it directly.
compositionalSubstitutionErrorKeepsParseSource :: TestTree
compositionalSubstitutionErrorKeepsParseSource =
    Tasty.HUnit.testCase "a compositional substitution error keeps its parse source" $ do
        bad <-
            Import.assertNoImports
                =<< Core.throws (Parser.exprFromText "(substitution)" "1 : Bool\n")
        parsed <- Core.throws (Parser.exprFromText "(test)" "Bad : Natural\n")
        let status0 =
                (Import.emptyStatus ".")
                    { Import._substitutions = Map.fromList [("Bad", bad)] }
        checked <-
            State.evalStateT
                (Import.typecheckWithAlreadyCheckedImports Context.empty parsed)
                status0
        case checked of
            Just (Left err) ->
                Tasty.HUnit.assertBool (show err) $
                    "(substitution)" `List.isInfixOf` show err
            Just (Right _) ->
                Tasty.HUnit.assertFailure
                    "ill-typed substitution should not succeed"
            Nothing ->
                Tasty.HUnit.assertFailure
                    "compositional checker should report the type error"

-- | An ordered substitution can introduce a name that a later entry maps.
--   That name survives the first pass.  Shared and inlined loads must both
--   keep it, including when an unused @?@ arm was never cached.
orderedSubstitutionDoesNotApplyTwice :: TestTree
orderedSubstitutionDoesNotApplyTwice =
    Tasty.testGroup "ordered substitution is applied once"
        [ substitutionCase "shared and inlined loads" False
        , substitutionCase "unknown kept arm" True
        ]
  where
    substitutionCase name dropAlts =
        Tasty.HUnit.testCase name $
            Temp.withSystemTempDirectory "dhall-ordered-subst" $ \dir -> do
                Text.IO.writeFile (dir </> "child.dhall") "A\n"
                Text.IO.writeFile
                    (dir </> "wrapper.dhall")
                    "./child.dhall ? ./missing.dhall\n"
                parsed <-
                    Core.throws
                        (Parser.exprFromText "(test)" "./wrapper.dhall\n")
                true <-
                    Import.assertNoImports
                        =<< Core.throws
                            (Parser.exprFromText "(substitution)" "True\n")
                let substitutions =
                        Map.fromList
                            [ ("B", true)
                            , ("A", Core.Var "B")
                            ]
                    starting =
                        Context.insert "B" Core.Bool Context.empty
                    status0 =
                        withOrderedSubstitution dropAlts dir substitutions starting
                (inlined, inlinedStatus) <-
                    State.runStateT (Import.loadWith parsed) status0
                (sharedResolved, sharedStatus) <-
                    State.runStateT (Import.loadWithShared parsed) status0
                Core.denote inlined
                    Tasty.HUnit.@?= (Core.Var "B" :: Core.Expr Void Void)
                Core.denote (fst sharedResolved)
                    Tasty.HUnit.@?= (Core.Var "B" :: Core.Expr Void Void)
                inlinedType <-
                    State.evalStateT
                        (Import.typecheckLoaded parsed inlined)
                        inlinedStatus
                sharedType <-
                    State.evalStateT
                        (Import.typecheckLoaded parsed (fst sharedResolved))
                        sharedStatus
                case (inlinedType, sharedType) of
                    (Right inlinedTyp, Right sharedTyp) -> do
                        Core.denote inlinedTyp
                            Tasty.HUnit.@?= (Core.Bool :: Core.Expr Void Void)
                        Core.denote sharedTyp
                            Tasty.HUnit.@?= (Core.Bool :: Core.Expr Void Void)
                    (Left err, _) ->
                        Tasty.HUnit.assertFailure (show err)
                    (_, Left err) ->
                        Tasty.HUnit.assertFailure (show err)

    withOrderedSubstitution dropAlts dir substitutions starting =
        let status =
                (Import.emptyStatus dir)
                    { Import._semanticCacheMode = Import.IgnoreSemanticCache
                    , Import._substitutions = substitutions
                    , Import._startingContext = starting
                    }
        in  if dropAlts
                then
                    status
                        { Import._resolveImports = \expr -> do
                            resolved <- Import._resolveImports status expr
                            State.modify' (\s -> s { Import._resolvedAlts = Map.empty })
                            return resolved
                        }
                else status

-- | After a successful resolve, the inlined value must not still contain
--   @?@, even when both arms were already cached.
graftedAlternativeIsResolved :: TestTree
graftedAlternativeIsResolved =
    Tasty.HUnit.testCase "grafting a preloaded alternative drops the unused arm" $
        Temp.withSystemTempDirectory "dhall-graft-alt" $ \dir -> do
            Text.IO.writeFile (dir </> "left.dhall") "1\n"
            Text.IO.writeFile (dir </> "right.dhall") "2\n"
            Text.IO.writeFile
                (dir </> "wrapper.dhall")
                "./left.dhall ? ./right.dhall\n"
            leftParsed <-
                Core.throws (Parser.exprFromText "(test)" "./left.dhall\n")
            rightParsed <-
                Core.throws (Parser.exprFromText "(test)" "./right.dhall\n")
            wrapperParsed <-
                Core.throws (Parser.exprFromText "(test)" "./wrapper.dhall\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            status1 <- State.execStateT (Import.loadWith leftParsed) status0
            status2 <- State.execStateT (Import.loadWith rightParsed) status1
            (inlined, _) <-
                State.runStateT (Import.loadWith wrapperParsed) status2
            ((sharedInlined, _), _) <-
                State.runStateT (Import.loadWithShared wrapperParsed) status2
            Tasty.HUnit.assertBool
                "inlined load still contains ?"
                (not (hasImportAlt inlined))
            (Core.denote inlined :: Core.Expr Void Void)
                Tasty.HUnit.@?= Core.denote sharedInlined
            Core.denote inlined
                Tasty.HUnit.@?= (Core.NaturalLit 1 :: Core.Expr Void Void)

-- | After 'loadWithShared', hashing must still evaluate the retained twin.
--   Replacing those bodies changes the hash result only if the twin is used.
postLoadHashUsesRetainedTwin :: TestTree
postLoadHashUsesRetainedTwin =
    Tasty.HUnit.testCase "post-load hash evaluates the retained twin" $
        Temp.withSystemTempDirectory "dhall-post-load-hash" $ \dir -> do
            Text.IO.writeFile (dir </> "leaf.dhall") "1\n"
            Text.IO.writeFile (dir </> "mid.dhall") "./leaf.dhall\n"
            Text.IO.writeFile
                (dir </> "root.dhall")
                "{ a = ./mid.dhall, b = ./mid.dhall }\n"
            parsed <-
                Core.throws (Parser.exprFromText "(test)" "./root.dhall\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            (_, status1) <-
                State.runStateT (Import.loadWithShared parsed) status0
            Tasty.HUnit.assertBool
                "loadWithShared restores shared evaluation"
                (not (Import._sharedEvaluation status1))
            root <-
                case Import.singleCodeImport parsed of
                    Just import_ ->
                        pure import_
                    Nothing ->
                        Tasty.HUnit.assertFailure "root expression is not a single import"
            maybeSemantics <-
                Import.lookupCachedImportSemantics status1 root
            importSemantics <-
                case maybeSemantics of
                    Just sem ->
                        pure sem
                    Nothing ->
                        Tasty.HUnit.assertFailure "root import was not cached"
            let replaced =
                    status1
                        { Import._importBodies =
                            fmap
                                ( \body ->
                                    case Core.shallowDenote body of
                                        Core.NaturalLit 1 ->
                                            Core.NaturalLit 99
                                        _ ->
                                            body
                                )
                                (Import._importBodies status1)
                        }
            hashed <-
                Import.alphaBetaNormalForIntegrityHash
                    replaced
                    Nothing
                    root
                    importSemantics
            let expected =
                    Core.RecordLit
                        ( Map.fromList
                            [ ("a", Core.makeRecordField (Core.NaturalLit 99))
                            , ("b", Core.makeRecordField (Core.NaturalLit 99))
                            ]
                        )
            hashed Tasty.HUnit.@?= (expected :: Core.Expr Void Void)

-- | The integrity helper must use the normalizer it was given, even when
--   'Status' carries a different one.
integrityHashHonorsExplicitNormalizer :: TestTree
integrityHashHonorsExplicitNormalizer =
    Tasty.HUnit.testCase "integrity hash uses the explicit normalizer" $
        Temp.withSystemTempDirectory "dhall-hash-normalizer" $ \dir -> do
            Text.IO.writeFile (dir </> "child.dhall") "0\n"
            parsed <-
                Core.throws (Parser.exprFromText "(test)" "./child.dhall\n")
            let custom =
                    Core.ReifiedNormalizer
                        ( pure
                            . (\expr ->
                                case expr of
                                    Core.NaturalLit 0 ->
                                        Just (Core.NaturalLit 7)
                                    _ ->
                                        Nothing
                              )
                        )
                status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            (_, status1) <-
                State.runStateT (Import.loadWithShared parsed) status0
            child <-
                case Import.singleCodeImport parsed of
                    Just import_ ->
                        pure import_
                    Nothing ->
                        Tasty.HUnit.assertFailure "child expression is not a single import"
            maybeSemantics <-
                Import.lookupCachedImportSemantics status1 child
            importSemantics <-
                case maybeSemantics of
                    Just sem ->
                        pure sem
                    Nothing ->
                        Tasty.HUnit.assertFailure "child import was not cached"
            overridden <-
                Import.alphaBetaNormalForIntegrityHash
                    status1
                    (Just custom)
                    child
                    importSemantics
            overridden Tasty.HUnit.@?= (Core.NaturalLit 7 :: Core.Expr Void Void)
            let statusCustom = status1 { Import._normalizer = Just custom }
            builtin <-
                Import.alphaBetaNormalForIntegrityHash
                    statusCustom
                    Nothing
                    child
                    importSemantics
            builtin Tasty.HUnit.@?= (Core.NaturalLit 0 :: Core.Expr Void Void)

-- | Cache membership is not evidence of which @?@ arm loaded.  An unnoted
--   alternative with no recorded choice must decline compositional checking.
unknownAlternativeDoesNotGuessFromCache :: TestTree
unknownAlternativeDoesNotGuessFromCache =
    Tasty.HUnit.testCase "unknown ? arm does not guess from the cache" $
        Temp.withSystemTempDirectory "dhall-unknown-arm-ast" $ \dir -> do
            Text.IO.writeFile (dir </> "left.dhall") "1\n"
            Text.IO.writeFile (dir </> "right.dhall") "True\n"
            leftParsed <-
                Core.throws (Parser.exprFromText "(test)" "./left.dhall\n")
            rightParsed <-
                Core.throws (Parser.exprFromText "(test)" "./right.dhall\n")
            altParsed <-
                Core.throws
                    ( Parser.exprFromText
                        "(test)"
                        "./left.dhall ? ./right.dhall\n"
                    )
            let unnoted = Core.shallowDenote altParsed
                status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            status1 <- State.execStateT (Import.loadWith leftParsed) status0
            status2 <- State.execStateT (Import.loadWith rightParsed) status1
            checked <-
                State.evalStateT
                    ( Import.typecheckWithAlreadyCheckedImports
                        Context.empty
                        unnoted
                    )
                    status2
            case checked of
                Nothing ->
                    pure ()
                Just other ->
                    Tasty.HUnit.assertFailure
                        ( "unknown alternative should decline compositional checking: "
                            <> show other
                        )

-- | A diamond can be type-checked, hashed, and normalized after one shared
--   load.  Sharing lasts for one evaluation, and the three results still
--   agree with the inlined normal form.
diamondSharingAcrossLoadPhases :: TestTree
diamondSharingAcrossLoadPhases =
    Tasty.HUnit.testCase "diamond typecheck, hash, and normalize agree" $
        Temp.withSystemTempDirectory "dhall-diamond-phases" $ \dir -> do
            Text.IO.writeFile (dir </> "leaf.dhall") "1 + 1\n"
            Text.IO.writeFile (dir </> "mid.dhall") "./leaf.dhall\n"
            Text.IO.writeFile
                (dir </> "root.dhall")
                "{ a = ./mid.dhall, b = ./mid.dhall }\n"
            parsed <-
                Core.throws (Parser.exprFromText "(test)" "./root.dhall\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            ((resolved, twin), status1) <-
                State.runStateT (Import.loadWithShared parsed) status0
            checked <-
                State.evalStateT (Import.typecheckLoaded parsed resolved) status1
            case checked of
                Right _ ->
                    pure ()
                Left err ->
                    Tasty.HUnit.assertFailure (show err)
            root <-
                case Import.singleCodeImport parsed of
                    Just import_ ->
                        pure import_
                    Nothing ->
                        Tasty.HUnit.assertFailure "root expression is not a single import"
            maybeSemantics <-
                Import.lookupCachedImportSemantics status1 root
            importSemantics <-
                case maybeSemantics of
                    Just sem ->
                        pure sem
                    Nothing ->
                        Tasty.HUnit.assertFailure "root import was not cached"
            hashed <-
                Import.alphaBetaNormalForIntegrityHash
                    status1
                    Nothing
                    root
                    importSemantics
            let normalized =
                    Core.denote (Import.normalizeLoaded status1 twin)
                        :: Core.Expr Void Void
                expected =
                    Core.RecordLit
                        ( Map.fromList
                            [ ("a", Core.makeRecordField (Core.NaturalLit 2))
                            , ("b", Core.makeRecordField (Core.NaturalLit 2))
                            ]
                        )
            hashed Tasty.HUnit.@?= expected
            Core.alphaNormalize normalized Tasty.HUnit.@?= expected

-- | A substitution value can contain @?@.  Both load paths select the
--   kept arm instead of crashing or leaving the alternative in the result.
substitutionIntroducesAlternative :: TestTree
substitutionIntroducesAlternative =
    Tasty.HUnit.testCase "substitution that introduces ? selects one arm" $
        Temp.withSystemTempDirectory "dhall-subst-alt" $ \dir -> do
            Text.IO.writeFile (dir </> "child.dhall") "A\n"
            parsed <-
                Core.throws (Parser.exprFromText "(test)" "./child.dhall\n")
            alternative <-
                Import.assertNoImports
                    =<< Core.throws (Parser.exprFromText "(substitution)" "1 ? 2\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache
                        , Import._substitutions = Map.fromList [("A", alternative)]
                        }
            (inlined, _) <- State.runStateT (Import.loadWith parsed) status0
            ((shared, _), _) <-
                State.runStateT (Import.loadWithShared parsed) status0
            Tasty.HUnit.assertBool
                "inlined load still contains ?"
                (not (hasImportAlt inlined))
            Core.denote inlined
                Tasty.HUnit.@?= (Core.NaturalLit 1 :: Core.Expr Void Void)
            Core.denote shared
                Tasty.HUnit.@?= (Core.NaturalLit 1 :: Core.Expr Void Void)

-- | The second substitution entry must not be applied.  @A@ becomes the
--   free name @B@, so the load fails.  Applying the map twice would turn
--   that name into @True@ and the load would succeed.
orderedSubstitutionLeavesUnboundName :: TestTree
orderedSubstitutionLeavesUnboundName =
    Tasty.HUnit.testCase "ordered substitution leaves the introduced name free" $
        Temp.withSystemTempDirectory "dhall-ordered-unbound" $ \dir -> do
            Text.IO.writeFile (dir </> "child.dhall") "A\n"
            parsed <-
                Core.throws (Parser.exprFromText "(test)" "./child.dhall\n")
            true <-
                Import.assertNoImports
                    =<< Core.throws (Parser.exprFromText "(substitution)" "True\n")
            nameB <-
                Import.assertNoImports
                    =<< Core.throws (Parser.exprFromText "(substitution)" "B\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache
                        , Import._substitutions =
                            Map.fromList [("B", true), ("A", nameB)]
                        }
            inlined <-
                Exception.try (State.runStateT (Import.loadWith parsed) status0)
                    :: IO (Either SomeException (Core.Expr Parser.Src Void, Import.Status))
            shared <-
                Exception.try (State.runStateT (Import.loadWithShared parsed) status0)
                    :: IO (Either SomeException ((Core.Expr Parser.Src Void, Core.Expr Parser.Src Import.ImportRef), Import.Status))
            assertUnboundName "inlined" inlined
            case shared of
                Left err ->
                    Tasty.HUnit.assertBool (show err) ("Unbound variable" `List.isInfixOf` show err)
                Right ((expr, _), _) ->
                    Tasty.HUnit.assertFailure
                        ("shared load should not succeed: " <> show (Core.pretty expr))
  where
    assertUnboundName label (Left err) =
        Tasty.HUnit.assertBool (label <> ": " <> show err) $
            "Unbound variable" `List.isInfixOf` show err
    assertUnboundName label (Right (expr, _)) =
        Tasty.HUnit.assertFailure
            (label <> " load should not succeed: " <> show (Core.pretty expr))

-- | A custom normalizer still applies when the import is already marked
--   normalized.  That mark belongs to the normalizer that produced it.
alreadyNormalizedIntegrityHashHonorsCustomNormalizer :: TestTree
alreadyNormalizedIntegrityHashHonorsCustomNormalizer =
    Tasty.HUnit.testCase "already-normalized integrity hash uses the explicit normalizer" $
        Temp.withSystemTempDirectory "dhall-hash-already" $ \dir -> do
            Text.IO.writeFile (dir </> "child.dhall") "0\n"
            childParsed <-
                Core.throws (Parser.exprFromText "(test)" "./child.dhall\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            ((_, childTwin), childStatus) <-
                State.runStateT (Import.loadWithShared childParsed) status0
            let childNF =
                    Core.alphaNormalize
                        ( Core.denote (Import.normalizeLoaded childStatus childTwin)
                            :: Core.Expr Void Void
                        )
                hashText = Import.hashExpressionToCode childNF
            hashedParsed <-
                Core.throws
                    ( Parser.exprFromText
                        "(test)"
                        ("./child.dhall " <> hashText <> "\n")
                    )
            (_, status1) <-
                State.runStateT (Import.loadWithShared hashedParsed) status0
            child <-
                case Import.singleCodeImport hashedParsed of
                    Just import_ ->
                        pure import_
                    Nothing ->
                        Tasty.HUnit.assertFailure "hashed expression is not a single import"
            importSemantics <- Import.lookupCachedImportSemantics status1 child
            semantics <-
                case importSemantics of
                    Just sem ->
                        pure sem
                    Nothing ->
                        Tasty.HUnit.assertFailure "hashed import was not cached"
            case Import.importNormalizationStatus semantics of
                Import.AlreadyNormalized ->
                    pure ()
                Import.TypecheckedOnly ->
                    Tasty.HUnit.assertFailure
                        "hashed import should be already normalized"
            let custom =
                    Core.ReifiedNormalizer
                        ( pure
                            . (\expr ->
                                case expr of
                                    Core.NaturalLit 0 ->
                                        Just (Core.NaturalLit 7)
                                    _ ->
                                        Nothing
                              )
                        )
            overridden <-
                Import.alphaBetaNormalForIntegrityHash
                    status1
                    (Just custom)
                    child
                    semantics
            overridden Tasty.HUnit.@?= (Core.NaturalLit 7 :: Core.Expr Void Void)
            builtin <-
                Import.alphaBetaNormalForIntegrityHash
                    status1
                    Nothing
                    child
                    semantics
            builtin Tasty.HUnit.@?= (Core.NaturalLit 0 :: Core.Expr Void Void)

-- | Dropping bodies after a shared load must hash the inlined value.
--   Poisoned bodies would change the result if the twin were still used.
postLoadHashWithoutBodiesUsesInlined :: TestTree
postLoadHashWithoutBodiesUsesInlined =
    Tasty.HUnit.testCase "post-load hash without bodies uses the inlined tree" $
        Temp.withSystemTempDirectory "dhall-hash-no-bodies" $ \dir -> do
            Text.IO.writeFile (dir </> "leaf.dhall") "1\n"
            Text.IO.writeFile (dir </> "mid.dhall") "./leaf.dhall\n"
            Text.IO.writeFile
                (dir </> "root.dhall")
                "{ a = ./mid.dhall, b = ./mid.dhall }\n"
            parsed <-
                Core.throws (Parser.exprFromText "(test)" "./root.dhall\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache
                        , Import._keepImportBodies = False
                        }
            (_, status1) <-
                State.runStateT (Import.loadWithShared parsed) status0
            root <-
                case Import.singleCodeImport parsed of
                    Just import_ ->
                        pure import_
                    Nothing ->
                        Tasty.HUnit.assertFailure "root expression is not a single import"
            maybeSemantics <-
                Import.lookupCachedImportSemantics status1 root
            importSemantics <-
                case maybeSemantics of
                    Just sem ->
                        pure sem
                    Nothing ->
                        Tasty.HUnit.assertFailure "root import was not cached"
            let poisoned =
                    status1
                        { Import._importBodies =
                            fmap (const (Core.NaturalLit 99))
                                (Import._importBodies status1)
                        }
            hashed <-
                Import.alphaBetaNormalForIntegrityHash
                    poisoned
                    Nothing
                    root
                    importSemantics
            let expected =
                    Core.RecordLit
                        ( Map.fromList
                            [ ("a", Core.makeRecordField (Core.NaturalLit 1))
                            , ("b", Core.makeRecordField (Core.NaturalLit 1))
                            ]
                        )
            hashed Tasty.HUnit.@?= (expected :: Core.Expr Void Void)

-- | A retained twin with a missing body must hash the inlined value.
--   Evaluating that twin would fail, and poisoned remaining bodies would
--   change the result.
postLoadHashWithMissingBodyUsesInlined :: TestTree
postLoadHashWithMissingBodyUsesInlined =
    Tasty.HUnit.testCase "post-load hash with a missing body uses the inlined tree" $
        Temp.withSystemTempDirectory "dhall-hash-missing-body" $ \dir -> do
            Text.IO.writeFile (dir </> "leaf.dhall") "1\n"
            Text.IO.writeFile (dir </> "mid.dhall") "./leaf.dhall\n"
            Text.IO.writeFile
                (dir </> "root.dhall")
                "{ a = ./mid.dhall, b = ./mid.dhall }\n"
            parsed <-
                Core.throws (Parser.exprFromText "(test)" "./root.dhall\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            (_, status1) <-
                State.runStateT (Import.loadWithShared parsed) status0
            root <-
                case Import.singleCodeImport parsed of
                    Just import_ ->
                        pure import_
                    Nothing ->
                        Tasty.HUnit.assertFailure "root expression is not a single import"
            maybeSemantics <-
                Import.lookupCachedImportSemantics status1 root
            importSemantics <-
                case maybeSemantics of
                    Just sem ->
                        pure sem
                    Nothing ->
                        Tasty.HUnit.assertFailure "root import was not cached"
            missingLeaf <-
                case
                    [ ref
                    | (ref, body) <- Map.toList (Import._importBodies status1)
                    , Core.NaturalLit 1 <- [ Core.shallowDenote body ]
                    ] of
                    [] ->
                        Tasty.HUnit.assertFailure "leaf body was not kept"
                    ref : _ ->
                        pure
                            status1
                                { Import._importBodies =
                                    Map.delete ref (Import._importBodies status1)
                                }
            hashed <-
                Import.alphaBetaNormalForIntegrityHash
                    missingLeaf
                    Nothing
                    root
                    importSemantics
            let expected =
                    Core.RecordLit
                        ( Map.fromList
                            [ ("a", Core.makeRecordField (Core.NaturalLit 1))
                            , ("b", Core.makeRecordField (Core.NaturalLit 1))
                            ]
                        )
            hashed Tasty.HUnit.@?= (expected :: Core.Expr Void Void)

-- | A custom normalizer hashes the inlined value, so poisoned twins are
--   ignored.
customNormalizerIgnoresPoisonedTwin :: TestTree
customNormalizerIgnoresPoisonedTwin =
    Tasty.HUnit.testCase "custom normalizer ignores a poisoned twin" $
        Temp.withSystemTempDirectory "dhall-hash-custom-twin" $ \dir -> do
            Text.IO.writeFile (dir </> "child.dhall") "1\n"
            parsed <-
                Core.throws (Parser.exprFromText "(test)" "./child.dhall\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            (_, status1) <-
                State.runStateT (Import.loadWithShared parsed) status0
            child <-
                case Import.singleCodeImport parsed of
                    Just import_ ->
                        pure import_
                    Nothing ->
                        Tasty.HUnit.assertFailure "child expression is not a single import"
            maybeSemantics <-
                Import.lookupCachedImportSemantics status1 child
            importSemantics <-
                case maybeSemantics of
                    Just sem ->
                        pure sem
                    Nothing ->
                        Tasty.HUnit.assertFailure "child import was not cached"
            let poisoned =
                    status1
                        { Import._importBodies =
                            fmap
                                ( \body ->
                                    case Core.shallowDenote body of
                                        Core.NaturalLit 1 ->
                                            Core.NaturalLit 99
                                        _ ->
                                            body
                                )
                                (Import._importBodies status1)
                        }
                custom =
                    Core.ReifiedNormalizer
                        ( pure
                            . (\expr ->
                                case expr of
                                    Core.NaturalLit 1 ->
                                        Just (Core.NaturalLit 7)
                                    _ ->
                                        Nothing
                              )
                        )
            hashed <-
                Import.alphaBetaNormalForIntegrityHash
                    poisoned
                    (Just custom)
                    child
                    importSemantics
            hashed Tasty.HUnit.@?= (Core.NaturalLit 7 :: Core.Expr Void Void)

-- | Opportunistic cache fill hashes the substituted fallback.
--   A matching fill returns the normal form and writes the semantic cache.
opportunisticFillSeesSubstitutedFallback :: TestTree
opportunisticFillSeesSubstitutedFallback =
    Tasty.HUnit.testCase "opportunistic fill hashes the substituted fallback" $
        Temp.withSystemTempDirectory "dhall-fill-subst-cache" $ \cacheDir ->
            Temp.withSystemTempDirectory "dhall-fill-subst" $ \dir -> do
                originalCache <- lookupEnv "XDG_CACHE_HOME"
                Exception.bracket
                    (setEnv "XDG_CACHE_HOME" cacheDir)
                    (\_ ->
                        maybe
                            (unsetEnv "XDG_CACHE_HOME")
                            (setEnv "XDG_CACHE_HOME")
                            originalCache)
                    $ \_ -> do
                        Text.IO.writeFile (dir </> "fallback.dhall") "A\n"
                        one <-
                            Import.assertNoImports
                                =<< Core.throws (Parser.exprFromText "(substitution)" "1 + 1\n")
                        let substitutions = Map.fromList [("A", one)]
                            status0 =
                                (Import.emptyStatus dir)
                                    { Import._semanticCacheMode = Import.IgnoreSemanticCache
                                    , Import._substitutions = substitutions
                                    }
                        fallbackParsed <-
                            Core.throws (Parser.exprFromText "(test)" "./fallback.dhall\n")
                        ((_, fallbackTwin), fallbackStatus) <-
                            State.runStateT (Import.loadWithShared fallbackParsed) status0
                        let fallbackNF =
                                Core.alphaNormalize
                                    ( Core.denote
                                        (Import.normalizeLoaded fallbackStatus fallbackTwin)
                                        :: Core.Expr Void Void
                                    )
                            hashText = Import.hashExpressionToCode fallbackNF
                            cacheFile =
                                cacheDir
                                    </> "dhall"
                                    </> ( "1220"
                                            <> show (Import.hashExpression fallbackNF)
                                        )
                        fillParsed <-
                            Core.throws
                                ( Parser.exprFromText
                                    "(test)"
                                    ("missing " <> hashText <> " ? ./fallback.dhall\n")
                                )
                        (inlined, _) <- State.runStateT (Import.loadWith fillParsed) status0
                        Core.denote inlined
                            Tasty.HUnit.@?= (Core.NaturalLit 2 :: Core.Expr Void Void)
                        cached <- Directory.doesFileExist cacheFile
                        Tasty.HUnit.assertBool
                            "substituted fallback should fill the semantic cache"
                            cached
                        Directory.removeFile cacheFile
                        ((shared, _), _) <-
                            State.runStateT (Import.loadWithShared fillParsed) status0
                        Core.denote shared
                            Tasty.HUnit.@?= (Core.NaturalLit 2 :: Core.Expr Void Void)
                        cachedShared <- Directory.doesFileExist cacheFile
                        Tasty.HUnit.assertBool
                            "shared load should fill the semantic cache"
                            cachedShared

-- | A substitution that introduces @?@ can still produce a type error.
--   The compositional checker must drop that arm after the annotated
--   walk, so the error keeps the substitution parse source.
compositionalSubstitutionAlternativeErrorKeepsParseSource :: TestTree
compositionalSubstitutionAlternativeErrorKeepsParseSource =
    Tasty.testGroup
        "a compositional error after a substitution that introduces ? keeps its parse source"
        [ Tasty.HUnit.testCase "annotation around the substituted alternative" $ do
            parsed <- Core.throws (Parser.exprFromText "(test)" "A : Bool\n")
            alternative <-
                Import.assertNoImports
                    =<< Core.throws (Parser.exprFromText "(substitution)" "(1 ? 2)\n")
            let status0 =
                    (Import.emptyStatus ".")
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache
                        , Import._substitutions = Map.fromList [("A", alternative)]
                        }
            (_, status') <-
                State.runStateT (Import.loadWithShared parsed) status0
            checked <-
                State.evalStateT
                    (Import.typecheckWithAlreadyCheckedImports Context.empty parsed)
                    status'
            case checked of
                Just (Left err) -> do
                    Tasty.HUnit.assertBool (show err) $
                        "Natural" `List.isInfixOf` show err
                    case Core.shallowDenote (TypeCheck.current err) of
                        Core.Annot value _ ->
                            case Core.shallowDenote value of
                                Core.NaturalLit 1 ->
                                    pure ()
                                other ->
                                    Tasty.HUnit.assertFailure
                                        ( "unused alternative was not dropped: "
                                            <> show other
                                        )
                        other ->
                            Tasty.HUnit.assertFailure
                                ("expected an annotated value, got " <> show other)
                Just (Right _) ->
                    Tasty.HUnit.assertFailure
                        "ill-typed substitution alternative should not succeed"
                Nothing ->
                    Tasty.HUnit.assertFailure
                        "compositional checker should report the type error"
        , Tasty.HUnit.testCase "root checker" $ do
            parsed <- Core.throws (Parser.exprFromText "(test)" "A : Natural\n")
            alternative <-
                Import.assertNoImports
                    =<< Core.throws
                        (Parser.exprFromText "(substitution)" "(1 : Bool) ? 2\n")
            let status0 =
                    (Import.emptyStatus ".")
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache
                        , Import._substitutions = Map.fromList [("A", alternative)]
                        }
            -- Root type-checking happens after the load, so an ill-typed
            -- root still records the kept @?@ arm.
            (_, status') <-
                State.runStateT (Import.loadWithShared parsed) status0
            checked <-
                State.evalStateT
                    (Import.typecheckWithAlreadyCheckedImports Context.empty parsed)
                    status'
            case checked of
                Just (Left err) ->
                    Tasty.HUnit.assertBool (show err) $
                        "(substitution)" `List.isInfixOf` show err
                Just (Right _) ->
                    Tasty.HUnit.assertFailure
                        "ill-typed substitution alternative should not succeed"
                Nothing ->
                    Tasty.HUnit.assertFailure
                        "compositional checker should report the type error"
        , Tasty.HUnit.testCase "imported file" $
            Temp.withSystemTempDirectory "dhall-subst-alt-error" $ \dir -> do
                Text.IO.writeFile (dir </> "child.dhall") "A : Natural\n"
                parsed <-
                    Core.throws (Parser.exprFromText "(test)" "./child.dhall\n")
                alternative <-
                    Import.assertNoImports
                        =<< Core.throws
                            ( Parser.exprFromText
                                "(substitution)"
                                "(1 : Bool) ? 2\n"
                            )
                let status0 =
                        (Import.emptyStatus dir)
                            { Import._semanticCacheMode = Import.IgnoreSemanticCache
                            , Import._substitutions =
                                Map.fromList [("A", alternative)]
                            }
                result <-
                    Exception.try
                        (State.runStateT (Import.loadWithShared parsed) status0)
                        :: IO
                            ( Either
                                SomeException
                                ( ( Core.Expr Parser.Src Void
                                  , Core.Expr Parser.Src Import.ImportRef
                                  )
                                , Import.Status
                                )
                            )
                case result of
                    Right _ ->
                        Tasty.HUnit.assertFailure
                            "ill-typed imported substitution should not succeed"
                    Left err ->
                        Tasty.HUnit.assertBool (show err) $
                            "(substitution)" `List.isInfixOf` show err
        ]

-- | A root substitution value can contain @?@.  Both load paths select
--   one arm.
rootSubstitutionIntroducesAlternative :: TestTree
rootSubstitutionIntroducesAlternative =
    Tasty.HUnit.testCase "a root substitution that introduces ? selects one arm" $ do
        parsed <- Core.throws (Parser.exprFromText "(test)" "A\n")
        alternative <-
            Import.assertNoImports
                =<< Core.throws (Parser.exprFromText "(substitution)" "1 ? 2\n")
        let status0 =
                (Import.emptyStatus ".")
                    { Import._semanticCacheMode = Import.IgnoreSemanticCache
                    , Import._substitutions = Map.fromList [("A", alternative)]
                    }
        (inlined, _) <- State.runStateT (Import.loadWith parsed) status0
        ((shared, _), _) <-
            State.runStateT (Import.loadWithShared parsed) status0
        Tasty.HUnit.assertBool
            "inlined load still contains ?"
            (not (hasImportAlt inlined))
        Core.denote inlined
            Tasty.HUnit.@?= (Core.NaturalLit 1 :: Core.Expr Void Void)
        Core.denote shared
            Tasty.HUnit.@?= (Core.NaturalLit 1 :: Core.Expr Void Void)

-- | Substituting into a @?@ can nest another @?@.  Resolution still
--   selects one arm.
nestedSubstitutionIntroducesAlternative :: TestTree
nestedSubstitutionIntroducesAlternative =
    Tasty.HUnit.testCase "a nested substitution that introduces ? selects one arm" $
        Temp.withSystemTempDirectory "dhall-nested-subst-alt" $ \dir -> do
            Text.IO.writeFile (dir </> "child.dhall") "A ? 9\n"
            parsed <-
                Core.throws (Parser.exprFromText "(test)" "./child.dhall\n")
            alternative <-
                Import.assertNoImports
                    =<< Core.throws (Parser.exprFromText "(substitution)" "1 ? 2\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache
                        , Import._substitutions = Map.fromList [("A", alternative)]
                        }
            (inlined, _) <- State.runStateT (Import.loadWith parsed) status0
            ((shared, _), _) <-
                State.runStateT (Import.loadWithShared parsed) status0
            Tasty.HUnit.assertBool
                "inlined load still contains ?"
                (not (hasImportAlt inlined))
            Core.denote inlined
                Tasty.HUnit.@?= (Core.NaturalLit 1 :: Core.Expr Void Void)
            Core.denote shared
                Tasty.HUnit.@?= (Core.NaturalLit 1 :: Core.Expr Void Void)

-- | A nested @1 ? 2@ writes a disk-cache entry.  A later load with an
--   empty memory cache still hits that entry.
nestedAlternativeDiskCacheHit :: TestTree
nestedAlternativeDiskCacheHit =
    Tasty.HUnit.testCase "a nested 1 ? 2 hits the disk cache on reload" $
        Temp.withSystemTempDirectory "dhall-nested-alt-cache" $ \cacheDir ->
            Temp.withSystemTempDirectory "dhall-nested-alt-src" $ \dir -> do
                originalCache <- lookupEnv "XDG_CACHE_HOME"
                Exception.bracket
                    (setEnv "XDG_CACHE_HOME" cacheDir)
                    (\_ ->
                        maybe
                            (unsetEnv "XDG_CACHE_HOME")
                            (setEnv "XDG_CACHE_HOME")
                            originalCache)
                    $ \_ -> do
                        Text.IO.writeFile (dir </> "child.dhall") "1 ? 2\n"
                        Text.IO.writeFile
                            (dir </> "parent.dhall")
                            "./child.dhall\n"
                        parentParsed <-
                            Core.throws
                                (Parser.exprFromText "(test)" "./parent.dhall\n")
                        let flags =
                                Import.defaultLogFlags { Import._logImport = True }
                        logRef <- IORef.newIORef []
                        let status0 =
                                (Import.emptyStatus dir)
                                    { Import._semanticCacheMode =
                                        Import.IgnoreSemanticCache
                                    , Import._logFlags = flags
                                    , Import._reportLog =
                                        \p m -> IORef.modifyIORef' logRef ((p, m) :)
                                    }
                        ((first, _), _) <-
                            State.runStateT
                                (Import.loadWithShared parentParsed)
                                status0
                        Core.denote first
                            Tasty.HUnit.@?=
                                (Core.NaturalLit 1 :: Core.Expr Void Void)
                        IORef.writeIORef logRef []
                        ((second, _), _) <-
                            State.runStateT
                                (Import.loadWithShared parentParsed)
                                status0
                        Core.denote second
                            Tasty.HUnit.@?=
                                (Core.NaturalLit 1 :: Core.Expr Void Void)
                        secondRun <- fmap reverse (IORef.readIORef logRef)
                        Tasty.HUnit.assertBool
                            ("expected Semisemantic cache hit log in " ++ show secondRun)
                            ( any
                                ( \(p, m) ->
                                    p == Import.LogImport
                                        && "Semisemantic cache hit" `Text.isInfixOf` m
                                )
                                secondRun
                            )

-- | Opportunistic cache fill applies ordered substitutions once.  The
--   fallback @A@ becomes the free name @B@.  Applying the map twice would
--   turn that name into @1 + 1@ and miss the requested hash of @B@.
opportunisticFillSeesOrderedSubstitution :: TestTree
opportunisticFillSeesOrderedSubstitution =
    Tasty.HUnit.testCase "opportunistic fill applies ordered substitutions once" $
        Temp.withSystemTempDirectory "dhall-fill-ordered-cache" $ \cacheDir ->
            Temp.withSystemTempDirectory "dhall-fill-ordered" $ \dir -> do
                originalCache <- lookupEnv "XDG_CACHE_HOME"
                Exception.bracket
                    (setEnv "XDG_CACHE_HOME" cacheDir)
                    (\_ ->
                        maybe
                            (unsetEnv "XDG_CACHE_HOME")
                            (setEnv "XDG_CACHE_HOME")
                            originalCache)
                    $ \_ -> do
                        Text.IO.writeFile (dir </> "fallback.dhall") "A\n"
                        plus <-
                            Import.assertNoImports
                                =<< Core.throws (Parser.exprFromText "(substitution)" "1 + 1\n")
                        let substitutions =
                                Map.fromList [("B", plus), ("A", Core.Var "B")]
                            starting = Context.insert "B" Core.Natural Context.empty
                            status0 =
                                (Import.emptyStatus dir)
                                    { Import._semanticCacheMode = Import.IgnoreSemanticCache
                                    , Import._substitutions = substitutions
                                    , Import._startingContext = starting
                                    }
                        fallbackParsed <-
                            Core.throws (Parser.exprFromText "(test)" "./fallback.dhall\n")
                        ((resolved, _), _) <-
                            State.runStateT (Import.loadWithShared fallbackParsed) status0
                        let fallbackNF =
                                Core.alphaNormalize (Core.denote resolved)
                            hashText = Import.hashExpressionToCode fallbackNF
                            cacheFile =
                                cacheDir
                                    </> "dhall"
                                    </> ( "1220"
                                            <> show (Import.hashExpression fallbackNF)
                                        )
                        fillParsed <-
                            Core.throws
                                ( Parser.exprFromText
                                    "(test)"
                                    ("missing " <> hashText <> " ? ./fallback.dhall\n")
                                )
                        (inlined, _) <- State.runStateT (Import.loadWith fillParsed) status0
                        Core.denote inlined
                            Tasty.HUnit.@?= (Core.Var "B" :: Core.Expr Void Void)
                        cached <- Directory.doesFileExist cacheFile
                        Tasty.HUnit.assertBool
                            "ordered substitution should still fill the semantic cache"
                            cached
                        Directory.removeFile cacheFile
                        ((shared, _), _) <-
                            State.runStateT (Import.loadWithShared fillParsed) status0
                        Core.denote shared
                            Tasty.HUnit.@?= (Core.Var "B" :: Core.Expr Void Void)
                        cachedShared <- Directory.doesFileExist cacheFile
                        Tasty.HUnit.assertBool
                            "shared load should fill the semantic cache"
                            cachedShared

-- | A collected hole can be imported again under @?@.  Grafting that child
--   must fall back to the inlined tree instead of crashing.
collectingCachedHoleInsideAlternative :: TestTree
collectingCachedHoleInsideAlternative =
    Tasty.HUnit.testCase "collecting a cached hole under ? does not crash" $
        Temp.withSystemTempDirectory "dhall-collect-hole-alt" $ \dir -> do
            Text.IO.writeFile (dir </> "b.dhall") "./does-not-exist.dhall\n"
            Text.IO.writeFile (dir </> "c.dhall") "./b.dhall\n"
            parsed <-
                Core.throws
                    ( Parser.exprFromText
                        "(test)"
                        "{ x = ./b.dhall, y = ./c.dhall ? 1 }\n"
                    )
            result <-
                Exception.try @SomeException
                    (Import.loadCollecting dir Import.IgnoreSemanticCache parsed)
            case result of
                Left err ->
                    Tasty.HUnit.assertFailure
                        ("collecting load crashed: " <> show err)
                Right (_resolved, errs) ->
                    Tasty.HUnit.assertBool
                        "missing import should be collected"
                        (not (null errs))

-- | Shared bodies are stored without source notes, matching the filled-in
--   import value.
sharedBodiesAreNoteFree :: TestTree
sharedBodiesAreNoteFree =
    Tasty.HUnit.testCase "shared bodies are stored without source notes" $
        Temp.withSystemTempDirectory "dhall-note-free-bodies" $ \dir -> do
            Text.IO.writeFile (dir </> "leaf.dhall") "1\n"
            Text.IO.writeFile (dir </> "mid.dhall") "./leaf.dhall\n"
            Text.IO.writeFile
                (dir </> "root.dhall")
                "{ a = ./mid.dhall, b = ./mid.dhall }\n"
            parsed <-
                Core.throws (Parser.exprFromText "(test)" "./root.dhall\n")
            let status0 =
                    (Import.emptyStatus dir)
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache }
            (_, status1) <-
                State.runStateT (Import.loadWithShared parsed) status0
            Tasty.HUnit.assertBool
                "shared load kept no bodies"
                (not (null (Map.toList (Import._importBodies status1))))
            Tasty.HUnit.assertBool
                "a retained body still contains a source note"
                ( all
                    (not . exprHasNote . snd)
                    (Map.toList (Import._importBodies status1))
                )

-- | The fragment checker used by the language server must keep a
--   substitution parse source after a substitution introduces @?@.
parsedInContextSubstitutionAlternativeErrorKeepsParseSource :: TestTree
parsedInContextSubstitutionAlternativeErrorKeepsParseSource =
    Tasty.HUnit.testCase
        "typecheckParsedInContext keeps a substitution parse source after ?"
        $ do
            parsed <- Core.throws (Parser.exprFromText "(test)" "A : Natural\n")
            alternative <-
                Import.assertNoImports
                    =<< Core.throws
                        (Parser.exprFromText "(substitution)" "(1 : Bool) ? 2\n")
            let status0 =
                    (Import.emptyStatus ".")
                        { Import._semanticCacheMode = Import.IgnoreSemanticCache
                        , Import._substitutions = Map.fromList [("A", alternative)]
                        }
            (_, status') <-
                State.runStateT (Import.loadWithShared parsed) status0
            checked <-
                State.evalStateT
                    ( Import.typecheckParsedInContext
                        TypeCheck.emptyTypingContext
                        parsed
                    )
                    status'
            case checked of
                Just (Left err) ->
                    Tasty.HUnit.assertBool (show err) $
                        "(substitution)" `List.isInfixOf` show err
                Just (Right _) ->
                    Tasty.HUnit.assertFailure
                        "ill-typed substitution alternative should not succeed"
                Nothing ->
                    Tasty.HUnit.assertFailure
                        "compositional checker should report the type error"

-- | A substitution that introduces @?@ still writes a disk-cache entry.
--   A later load with an empty memory cache hits that entry.
substitutionAlternativeDiskCacheHit :: TestTree
substitutionAlternativeDiskCacheHit =
    Tasty.HUnit.testCase "a substitution that introduces ? hits the disk cache" $
        Temp.withSystemTempDirectory "dhall-subst-alt-cache" $ \cacheDir ->
            Temp.withSystemTempDirectory "dhall-subst-alt-src" $ \dir -> do
                originalCache <- lookupEnv "XDG_CACHE_HOME"
                Exception.bracket
                    (setEnv "XDG_CACHE_HOME" cacheDir)
                    (\_ ->
                        maybe
                            (unsetEnv "XDG_CACHE_HOME")
                            (setEnv "XDG_CACHE_HOME")
                            originalCache)
                    $ \_ -> do
                        Text.IO.writeFile (dir </> "child.dhall") "A\n"
                        parsed <-
                            Core.throws
                                (Parser.exprFromText "(test)" "./child.dhall\n")
                        alternative <-
                            Import.assertNoImports
                                =<< Core.throws
                                    (Parser.exprFromText "(substitution)" "1 ? 2\n")
                        let flags =
                                Import.defaultLogFlags { Import._logImport = True }
                        logRef <- IORef.newIORef []
                        let status0 =
                                (Import.emptyStatus dir)
                                    { Import._semanticCacheMode =
                                        Import.IgnoreSemanticCache
                                    , Import._substitutions =
                                        Map.fromList [("A", alternative)]
                                    , Import._logFlags = flags
                                    , Import._reportLog =
                                        \p m -> IORef.modifyIORef' logRef ((p, m) :)
                                    }
                        (first, _) <-
                            State.runStateT (Import.loadWithShared parsed) status0
                        Core.denote (fst first)
                            Tasty.HUnit.@?=
                                (Core.NaturalLit 1 :: Core.Expr Void Void)
                        IORef.writeIORef logRef []
                        (second, _) <-
                            State.runStateT (Import.loadWithShared parsed) status0
                        Core.denote (fst second)
                            Tasty.HUnit.@?=
                                (Core.NaturalLit 1 :: Core.Expr Void Void)
                        secondRun <- fmap reverse (IORef.readIORef logRef)
                        Tasty.HUnit.assertBool
                            ("expected Semisemantic cache hit log in " ++ show secondRun)
                            ( any
                                ( \(p, m) ->
                                    p == Import.LogImport
                                        && "Semisemantic cache hit" `Text.isInfixOf` m
                                )
                                secondRun
                            )

exprHasNote :: Core.Expr s a -> Bool
exprHasNote expression =
    case expression of
        Core.Note _ _ ->
            True
        other ->
            any exprHasNote (Lens.toListOf Core.subExpressions other)

hasImportAlt :: Core.Expr s a -> Bool
hasImportAlt expression =
    case Core.shallowDenote expression of
        Core.ImportAlt _ _ ->
            True
        other ->
            any hasImportAlt (Lens.toListOf Core.subExpressions other)

resolveShared
    :: FilePath
    -> IO (Core.Expr Parser.Src Void, Core.Expr Parser.Src Import.ImportRef, Import.Status)
resolveShared dir = do
    parsed <- sharedExpr
    let normalizer (Core.NaturalLit 0) = Just (Core.NaturalLit 7)
        normalizer _ = Nothing
        settings =
            Lens.set
                Dhall.normalizer
                (Just (Core.ReifiedNormalizer (pure . normalizer)))
                (Lens.set Dhall.rootDirectory dir Dhall.defaultInputSettings)
    Dhall.resolveSharedWithSettings settings parsed

sharedExpr :: IO (Core.Expr Parser.Src Core.Import)
sharedExpr =
    Core.throws (Parser.exprFromText "(test)" "{ a = ./shared.dhall, b = ./shared.dhall }\n")

normalizePair
    :: FilePath
    -> FilePath
    -> IO (Core.Expr Void Void, Core.Expr Void Void)
normalizePair dir file = do
    text <- Text.IO.readFile (dir </> file)
    parsed <- Core.throws (Parser.exprFromText file text)
    let status =
            (Import.emptyStatus dir)
                { Import._semanticCacheMode = Import.IgnoreSemanticCache }
    ((inlined, twin), status') <-
        State.runStateT (Import.loadWithShared parsed) status
    let sharedNF = Core.denote (Import.normalizeLoaded status' twin)
        inlinedNF = Core.denote (Core.normalize inlined)
    return (sharedNF, inlinedNF)

-- | 'Show' for import errors embeds ANSI colour.  'Import.plainShowImportError'
--   is that same text with the colour codes removed.
plainImportErrorTests :: TestTree
plainImportErrorTests =
    Tasty.testGroup "plain import errors"
        [ assertPlainImportError
            "missing file"
            (Import.MissingImports
                [Exception.toException (Import.MissingFile "missing.dhall")]
            )
            ["Missing file", "missing.dhall"]
        , assertPlainImportError
            "missing environment variable"
            (Import.MissingEnvironmentVariable "DHALL_MISSING")
            ["Missing environment variable", "DHALL_MISSING"]
        , assertPlainImportError
            "no valid imports"
            (Import.MissingImports [])
            ["No valid imports"]
        , assertPlainImportError
            "several failed imports"
            (Import.MissingImports
                [ Exception.toException (Import.MissingFile "a.dhall")
                , Exception.toException
                    (Import.MissingEnvironmentVariable "NOT_SET")
                ]
            )
            [ "Failed to resolve imports"
            , "Missing file"
            , "a.dhall"
            , "Missing environment variable"
            , "NOT_SET"
            ]
        , assertPlainImportError
            "hash mismatch"
            (Import.HashMismatch
                { Import.expectedHash =
                    Dhall.Crypto.sha256Hash (ByteString.Char8.pack "expected")
                , Import.actualHash =
                    Dhall.Crypto.sha256Hash (ByteString.Char8.pack "actual")
                }
            )
            ["Import integrity check failed", "Expected hash:", "Actual hash:"]
        ]

assertPlainImportError :: Exception e => String -> e -> [String] -> TestTree
assertPlainImportError name exception fragments =
    Tasty.HUnit.testCase name $ do
        let coloured = show exception
        Tasty.HUnit.assertBool
            ("Show output should contain ANSI colour codes:\n" ++ coloured)
            (hasAnsi coloured)
        let plain = Import.plainShowImportError (Exception.toException exception)
        Tasty.HUnit.assertBool
            ("plainShowImportError should not contain ANSI colour codes:\n" ++ plain)
            (not (hasAnsi plain))
        mapM_
            (\fragment -> do
                Tasty.HUnit.assertBool
                    ("Show output should contain " ++ show fragment)
                    (fragment `List.isInfixOf` coloured)
                Tasty.HUnit.assertBool
                    ("plain output should contain " ++ show fragment)
                    (fragment `List.isInfixOf` plain)
            )
            fragments

hasAnsi :: String -> Bool
hasAnsi text = "\ESC[" `List.isInfixOf` text

-- | 'loadRelativeTo' throws on the first missing import.  'loadCollecting'
--   records every one.
collectImportErrorTests :: TestTree
collectImportErrorTests =
    Tasty.testGroup "collected import errors"
        [ Tasty.HUnit.testCase "load stops at the first missing import" $
            withTwoMissingImports $ \dir -> do
                expr <- parseParent dir
                result <-
                    Exception.try @SomeException
                        (Import.loadRelativeTo dir Import.IgnoreSemanticCache expr)
                case result of
                    Right _ ->
                        Tasty.HUnit.assertFailure "load succeeded"
                    Left err -> do
                        let paths = missingFilePaths err
                        assertPathMentioned "missing-a.dhall" paths
                        assertPathAbsent "missing-b.dhall" paths
        , Tasty.HUnit.testCase "CollectErrors returns every missing import" $
            withTwoMissingImports $ \dir -> do
                expr <- parseParent dir
                (_resolved, errs) <-
                    Import.loadCollecting dir Import.IgnoreSemanticCache expr
                let paths =
                        concatMap
                            (concatMap missingFilePaths . Import.collectedErrors)
                            errs
                Tasty.HUnit.assertEqual "number of failures" 2 (length errs)
                assertPathMentioned "missing-a.dhall" paths
                assertPathMentioned "missing-b.dhall" paths
        , Tasty.HUnit.testCase "CollectErrors returns missing imports in headers" $
            Temp.withSystemTempDirectory "dhall-collect-headers" $ \dir -> do
                -- The first import leaves a hole for headers.dhall, which the
                -- second one uses again.
                Text.IO.writeFile
                    (dir </> "headers.dhall")
                    "toMap { Authorization = ./missing-a.dhall }\n"
                Text.IO.writeFile
                    (dir </> "parent.dhall")
                    ( Text.unlines
                        [ "[ ./headers.dhall"
                        , ", https://example.com/a.dhall using ./headers.dhall"
                        , ", https://example.com/b.dhall using (toMap { X = ./missing-b.dhall })"
                        , ", https://example.com/c.dhall using ./missing-c.dhall"
                        , "]"
                        ]
                    )
                expr <- parseParent dir
                (_resolved, errs) <-
                    Import.loadCollecting dir Import.IgnoreSemanticCache expr
                let paths =
                        concatMap
                            (concatMap missingFilePaths . Import.collectedErrors)
                            errs
                Tasty.HUnit.assertEqual "number of failures" 3 (length errs)
                assertPathMentioned "missing-a.dhall" paths
                assertPathMentioned "missing-b.dhall" paths
                assertPathMentioned "missing-c.dhall" paths
        , Tasty.HUnit.testCase "CollectErrors reports a missing headers environment variable" $
            withUnsetEnv "DHALL_TEST_PR2910_HEADERS_COLLECT" $
                Temp.withSystemTempDirectory "dhall-collect-headers-env" $ \dir -> do
                    expr <-
                        parseExpr
                            "https://example.com/a.dhall using env:DHALL_TEST_PR2910_HEADERS_COLLECT\n"
                    (_resolved, errs) <-
                        Import.loadCollecting dir Import.IgnoreSemanticCache expr
                    let text = collectedErrorText errs
                    Tasty.HUnit.assertEqual "number of failures" 1 (length errs)
                    assertTextMentioned "Missing environment variable" text
                    assertTextMentioned "DHALL_TEST_PR2910_HEADERS_COLLECT" text
                    assertTextAbsent "doesn't match annotation" text
        , Tasty.HUnit.testCase "load reports a missing import in headers" $
            Temp.withSystemTempDirectory "dhall-failfast-headers" $ \dir -> do
                expr <-
                    parseExpr
                        "https://example.com/a.dhall using ./missing-headers.dhall\n"
                result <-
                    Exception.try @SomeException
                        (Import.loadRelativeTo dir Import.IgnoreSemanticCache expr)
                case result of
                    Right _ ->
                        Tasty.HUnit.assertFailure "load succeeded"
                    Left err -> do
                        let text = show err
                        assertTextMentioned "Missing file" text
                        assertTextMentioned "missing-headers.dhall" text
                        assertTextAbsent "doesn't match annotation" text
        , Tasty.HUnit.testCase "load reports a missing headers environment variable" $
            withUnsetEnv "DHALL_TEST_PR2910_HEADERS_FAILFAST" $
                Temp.withSystemTempDirectory "dhall-failfast-headers-env" $ \dir -> do
                    expr <-
                        parseExpr
                            "https://example.com/a.dhall using env:DHALL_TEST_PR2910_HEADERS_FAILFAST\n"
                    result <-
                        Exception.try @SomeException
                            (Import.loadRelativeTo dir Import.IgnoreSemanticCache expr)
                    case result of
                        Right _ ->
                            Tasty.HUnit.assertFailure "load succeeded"
                        Left err -> do
                            let text = show err
                            assertTextMentioned "Missing environment variable" text
                            assertTextMentioned "DHALL_TEST_PR2910_HEADERS_FAILFAST" text
                            assertTextAbsent "doesn't match annotation" text
        , Tasty.HUnit.testCase "CollectErrors returns every missing import in one headers expression" $
            Temp.withSystemTempDirectory "dhall-collect-headers-both" $ \dir -> do
                expr <-
                    parseExpr
                        ( "https://example.com/a.dhall using "
                            <> "(toMap { A = ./missing-a.dhall, B = ./missing-b.dhall })\n"
                        )
                (_resolved, errs) <-
                    Import.loadCollecting dir Import.IgnoreSemanticCache expr
                let paths =
                        concatMap
                            (concatMap missingFilePaths . Import.collectedErrors)
                            errs
                Tasty.HUnit.assertEqual "number of failures" 2 (length errs)
                assertPathMentioned "missing-a.dhall" paths
                assertPathMentioned "missing-b.dhall" paths
        , Tasty.HUnit.testCase "a failed headers import still allows a ? fallback" $
            withUnsetEnv "DHALL_TEST_PR2910_HEADERS_FALLBACK" $
                Temp.withSystemTempDirectory "dhall-headers-fallback" $ \dir -> do
                    expr <-
                        parseExpr
                            "https://example.com/a.dhall using (env:DHALL_TEST_PR2910_HEADERS_FALLBACK) ? 1\n"
                    resolved <-
                        Import.loadRelativeTo dir Import.IgnoreSemanticCache expr
                    Core.normalize resolved
                        Tasty.HUnit.@?= (Core.NaturalLit 1 :: Core.Expr Void Void)
        , Tasty.HUnit.testCase "CollectErrors reports missing headers for as Location" $
            withUnsetEnv "DHALL_TEST_PR2910_HEADERS_LOCATION" $
                Temp.withSystemTempDirectory "dhall-headers-location" $ \dir -> do
                    expr <-
                        parseExpr
                            "https://example.com/a.dhall using (env:DHALL_TEST_PR2910_HEADERS_LOCATION) as Location\n"
                    (_resolved, errs) <-
                        Import.loadCollecting dir Import.IgnoreSemanticCache expr
                    let text = collectedErrorText errs
                    Tasty.HUnit.assertBool "expected a headers failure" (not (null errs))
                    assertTextMentioned "Missing environment variable" text
                    assertTextMentioned "DHALL_TEST_PR2910_HEADERS_LOCATION" text
                    assertTextAbsent "doesn't match annotation" text
        , Tasty.HUnit.testCase "CollectErrors reports a decoding failure" $
            Temp.withSystemTempDirectory "dhall-collect-decode" $ \dir -> do
                ByteString.Char8.writeFile (dir </> "binary.dhall") "\xff\xfe"
                Text.IO.writeFile
                    (dir </> "parent.dhall")
                    "let a = ./binary.dhall as Text\nlet b = ./missing.dhall\nin { a, b }\n"
                expr <- parseParent dir
                (_resolved, errs) <-
                    Import.loadCollecting dir Import.IgnoreSemanticCache expr
                Tasty.HUnit.assertEqual "number of failures" 2 (length errs)
        , Tasty.HUnit.testCase "CollectErrors still reads Bytes after a Text decode fails" $
            Temp.withSystemTempDirectory "dhall-collect-text-bytes" $ \dir -> do
                ByteString.Char8.writeFile (dir </> "binary.dhall") "\xff\xfe"
                Text.IO.writeFile
                    (dir </> "parent.dhall")
                    "let t = ./binary.dhall as Text\nlet b = ./binary.dhall as Bytes\nin b\n"
                expr <- parseParent dir
                (_resolved, errs) <-
                    Import.loadCollecting dir Import.IgnoreSemanticCache expr
                Tasty.HUnit.assertEqual "number of failures" 1 (length errs)
        , Tasty.HUnit.testCase "a decoding failure is not recovered by ?" $
            Temp.withSystemTempDirectory "dhall-alt-decode" $ \dir -> do
                ByteString.Char8.writeFile (dir </> "binary.dhall") "\xff\xfe"
                Text.IO.writeFile
                    (dir </> "parent.dhall")
                    "./binary.dhall as Text ? \"ok\"\n"
                expr <- parseParent dir
                result <-
                    Exception.try
                        (Import.loadWithStatus (Import.emptyStatus dir) Import.IgnoreSemanticCache expr)
                        :: IO (Either SomeException (Core.Expr Parser.Src Void))
                case result of
                    Left _ ->
                        return ()
                    Right _ ->
                        Tasty.HUnit.assertFailure "? recovered from a decoding failure"
#if defined(WITH_HTTP)
        , Tasty.HUnit.testCase "CollectErrors reports an invalid URL and continues" $
            Temp.withSystemTempDirectory "dhall-collect-url" $ \dir -> do
                Text.IO.writeFile
                    (dir </> "parent.dhall")
                    "let a = http://example.com:99999/a.dhall\nlet b = ./missing.dhall\nin { a, b }\n"
                expr <- parseParent dir
                (_resolved, errs) <-
                    Import.loadCollecting dir Import.IgnoreSemanticCache expr
                Tasty.HUnit.assertEqual "number of failures" 2 (length errs)
#endif
        , Tasty.HUnit.testCase "CollectErrors reports missing headers for as Text" $
            withUnsetEnv "DHALL_TEST_PR2910_HEADERS_TEXT" $
                Temp.withSystemTempDirectory "dhall-headers-text" $ \dir -> do
                    expr <-
                        parseExpr
                            "https://example.com/a.dhall using (env:DHALL_TEST_PR2910_HEADERS_TEXT) as Text\n"
                    (_resolved, errs) <-
                        Import.loadCollecting dir Import.IgnoreSemanticCache expr
                    let text = collectedErrorText errs
                    Tasty.HUnit.assertBool "expected a headers failure" (not (null errs))
                    assertTextMentioned "Missing environment variable" text
                    assertTextMentioned "DHALL_TEST_PR2910_HEADERS_TEXT" text
                    assertTextAbsent "doesn't match annotation" text
        ]

withTwoMissingImports :: (FilePath -> IO a) -> IO a
withTwoMissingImports action =
    Temp.withSystemTempDirectory "dhall-collect-imports" $ \dir -> do
        Text.IO.writeFile
            (dir </> "parent.dhall")
            "[ ./missing-a.dhall, ./missing-b.dhall ]\n"
        action dir

parseParent :: FilePath -> IO (Core.Expr Parser.Src Core.Import)
parseParent dir = do
    text <- Text.IO.readFile (dir </> "parent.dhall")
    parseExpr text

parseExpr :: Text -> IO (Core.Expr Parser.Src Core.Import)
parseExpr text =
    Core.throws (Parser.exprFromText "(test)" text)

withUnsetEnv :: String -> IO a -> IO a
withUnsetEnv name action = do
    original <- lookupEnv name
    unsetEnv name
    action `Exception.finally` restore original
  where
    restore Nothing =
        unsetEnv name
    restore (Just value) =
        setEnv name value

collectedErrorText :: [Import.CollectedImportError] -> String
collectedErrorText errs =
    concatMap (concatMap show . Import.collectedErrors) errs

missingFilePaths :: SomeException -> [FilePath]
missingFilePaths exception =
    case Exception.fromException @(Parser.SourcedException Import.MissingImports) exception of
        Just (Parser.SourcedException _ (Import.MissingImports es)) ->
            concatMap missingFilePaths es
        Nothing ->
            case Exception.fromException @Import.MissingImports exception of
                Just (Import.MissingImports es) ->
                    concatMap missingFilePaths es
                Nothing ->
                    case Exception.fromException @(Import.Imported Import.MissingFile) exception of
                        Just (Import.Imported _ (Import.MissingFile path)) ->
                            [path]
                        Nothing ->
                            case Exception.fromException @Import.MissingFile exception of
                                Just (Import.MissingFile path) ->
                                    [path]
                                Nothing ->
                                    []

assertPathMentioned :: String -> [FilePath] -> IO ()
assertPathMentioned fragment paths =
    Tasty.HUnit.assertBool
        (fragment ++ " missing from " ++ show paths)
        (any (List.isInfixOf fragment) paths)

assertTextMentioned :: String -> String -> IO ()
assertTextMentioned fragment text =
    Tasty.HUnit.assertBool
        (fragment ++ " missing from " ++ text)
        (fragment `List.isInfixOf` text)

assertTextAbsent :: String -> String -> IO ()
assertTextAbsent fragment text =
    Tasty.HUnit.assertBool
        (fragment ++ " unexpectedly in " ++ text)
        (not (fragment `List.isInfixOf` text))

noRemoteTests :: TestTree
noRemoteTests =
    Tasty.testGroup "no-remote"
        [ expectRemoteDisabled "https://example.com/foo.dhall"
        , expectRemoteDisabled "https://example.com/foo.dhall as Text"
        , expectRemoteDisabled "https://example.com/foo.dhall as Bytes"
        , expectRemoteDisabled
            "https://example.com/foo.dhall sha256:e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        , Tasty.HUnit.testCase "https as Location" $ do
            expr <- resolveRejected "https://example.com/foo.dhall as Location"
            let rendered = Core.pretty (Core.denote expr)
            Tasty.HUnit.assertBool
                (Text.unpack rendered)
                (Text.isInfixOf ".Remote" rendered
                    && Text.isInfixOf "\"https://example.com/foo.dhall\"" rendered
                )
        , Tasty.HUnit.testCase "local as Text and as Bytes" $
            Temp.withSystemTempDirectory "no-remote" $ \dir -> do
                Text.IO.writeFile (dir </> "note.txt") "hello"
                ByteString.Char8.writeFile
                    (dir </> "note.bin")
                    (ByteString.Char8.pack "hi")
                textExpr <-
                    resolveIn dir Import.RejectRemoteImports "./note.txt as Text"
                bytesExpr <-
                    resolveIn dir Import.RejectRemoteImports "./note.bin as Bytes"
                Tasty.HUnit.assertEqual
                    "as Text"
                    (Core.TextLit (Core.Chunks [] "hello") :: Core.Expr Void Void)
                    (Core.denote textExpr :: Core.Expr Void Void)
                Tasty.HUnit.assertEqual
                    "as Bytes"
                    (Core.BytesLit (ByteString.Char8.pack "hi") :: Core.Expr Void Void)
                    (Core.denote bytesExpr :: Core.Expr Void Void)
        , Tasty.HUnit.testCase "env import" $
            Exception.bracket_
                (setEnv "DHALL_NO_REMOTE_TEST_VALUE" "1")
                (unsetEnv "DHALL_NO_REMOTE_TEST_VALUE")
                $ do
                    expr <- resolveRejected "env:DHALL_NO_REMOTE_TEST_VALUE"
                    Tasty.HUnit.assertEqual
                        "env"
                        (Core.NaturalLit 1 :: Core.Expr Void Void)
                        (Core.denote expr :: Core.Expr Void Void)
        , Tasty.HUnit.testCase "import alternative" $ do
            expr <- resolveRejected "https://example.com/foo.dhall ? 1"
            Tasty.HUnit.assertEqual
                "alternative"
                (Core.NaturalLit 1 :: Core.Expr Void Void)
                (Core.denote expr :: Core.Expr Void Void)
        ]

expectRemoteDisabled :: Text -> TestTree
expectRemoteDisabled code =
    Tasty.HUnit.testCase (Text.unpack code) $ do
        result <-
            Exception.try @SomeException
                (resolveRejected code)
        case remoteDisabledUrl result of
            Just url
                | "https://example.com/foo.dhall" `List.isInfixOf` url ->
                    pure ()
            other ->
                Tasty.HUnit.assertFailure
                    ("expected RemoteImportsDisabled, got " ++ show other)

remoteDisabledUrl :: Either SomeException (Core.Expr Parser.Src Void) -> Maybe String
remoteDisabledUrl (Right _) = Nothing
remoteDisabledUrl (Left some) =
    case missingImports some of
        Just [one]
            | Just (Import.Imported _ (Import.RemoteImportsDisabled url)) <-
                Exception.fromException one ->
                Just url
        _ ->
            Nothing
  where
    missingImports exception =
        case Exception.fromException @(Parser.SourcedException Import.MissingImports) exception of
            Just (Parser.SourcedException _ (Import.MissingImports es)) ->
                Just es
            Nothing ->
                case Exception.fromException @Import.MissingImports exception of
                    Just (Import.MissingImports es) ->
                        Just es
                    Nothing ->
                        Nothing

resolveRejected :: Text -> IO (Core.Expr Parser.Src Void)
resolveRejected = resolveIn "." Import.RejectRemoteImports

resolveIn
    :: FilePath
    -> Import.RemoteImportMode
    -> Text
    -> IO (Core.Expr Parser.Src Void)
resolveIn directory remoteImportMode code = do
    parsed <- Core.throws (Parser.exprFromText "(test)" code)
    let status =
            (Import.emptyStatus directory)
                { Import._remoteImportMode = remoteImportMode }
    State.evalStateT (Import.loadWith parsed) status

assertPathAbsent :: String -> [FilePath] -> IO ()
assertPathAbsent fragment paths =
    Tasty.HUnit.assertBool
        (fragment ++ " unexpectedly in " ++ show paths)
        (all (not . List.isInfixOf fragment) paths)

logFlagsTests :: TestTree
logFlagsTests =
    Tasty.testGroup "progress logging"
        [ Tasty.HUnit.testCase "defaultLogFlags emits no logs" $
            Temp.withSystemTempDirectory "dhall-log-test" $ \dir -> do
                Text.IO.writeFile (dir </> "dep.dhall") "1 + 2\n"
                events <- runWithLogs dir Import.defaultLogFlags "./dep.dhall"
                Tasty.HUnit.assertEqual "expected no logs" [] events
        , Tasty.HUnit.testCase "logImport logs uncached resolution and cache hits" $
            Temp.withSystemTempDirectory "dhall-log-test" $ \dir ->
                Temp.withSystemTempDirectory "dhall-log-cache" $ \cacheDir ->
                    Exception.bracket
                        (setEnv "XDG_CACHE_HOME" cacheDir)
                        (\_ -> unsetEnv "XDG_CACHE_HOME")
                        $ \_ -> do
                            Text.IO.writeFile (dir </> "dep.dhall") "1 + 2\n"
                            let flags = Import.defaultLogFlags { Import._logImport = True }
                            firstRun <- runWithLogs dir flags "./dep.dhall"
                            Tasty.HUnit.assertBool
                                ("expected Resolving log in " ++ show firstRun)
                                (any (\(p, m) -> p == Import.LogImport && "Resolving" `Text.isInfixOf` m) firstRun)
                            Tasty.HUnit.assertBool
                                ("expected no typecheck/NF logs in " ++ show firstRun)
                                (all (\(p, _) -> p == Import.LogImport) firstRun)

                            secondRun <- runWithLogs dir flags "./dep.dhall"
                            Tasty.HUnit.assertBool
                                ("expected Semisemantic cache hit log in " ++ show secondRun)
                                (any (\(p, m) -> p == Import.LogImport && "Semisemantic cache hit" `Text.isInfixOf` m) secondRun)
        , Tasty.HUnit.testCase "logTypecheck and logNF log typechecking and normalization" $
            Temp.withSystemTempDirectory "dhall-log-test" $ \dir -> do
                Text.IO.writeFile (dir </> "dep.dhall") "1 + 2\n"
                logRef <- IORef.newIORef []
                let flags = Import.LogFlags True True True
                    settings =
                          Lens.set Dhall.rootDirectory dir
                        . Lens.set Dhall.logFlags flags
                        . Lens.set Dhall.reportLog (\p m -> IORef.modifyIORef' logRef ((p, m) :))
                        $ Dhall.defaultInputSettings
                _ <- Dhall.inputExprWithSettings settings "./dep.dhall"
                events <- fmap reverse (IORef.readIORef logRef)
                Tasty.HUnit.assertBool
                    ("expected LogImport in " ++ show events)
                    (any ((== Import.LogImport) . fst) events)
                Tasty.HUnit.assertBool
                    ("expected LogTypecheck in " ++ show events)
                    (any ((== Import.LogTypecheck) . fst) events)
                Tasty.HUnit.assertBool
                    ("expected LogNF in " ++ show events)
                    (any ((== Import.LogNF) . fst) events)
        , Tasty.HUnit.testCase "remote import logs omit header secrets" $ do
            logRef <- IORef.newIORef []
            let flags = Import.defaultLogFlags { Import._logImport = True }
                code = "https://example.com/secret.dhall using [{ mapKey = \"Authorization\", mapValue = \"Bearer topsecret\" }]"
            parsed <- Core.throws (Parser.exprFromText "(test)" code)
            let status =
                    (Import.emptyStatus ".")
                        { Import._remote = \_ -> return "1 + 2\n"
                        , Import._logFlags = flags
                        , Import._reportLog = \p m -> IORef.modifyIORef' logRef ((p, m) :)
                        }
            _ <- State.evalStateT (Import.loadWith parsed) status
            events <- fmap reverse (IORef.readIORef logRef)
            Tasty.HUnit.assertBool
                ("expected Resolving log in " ++ show events)
                (any (\(_, m) -> "Resolving https://example.com/secret.dhall" `Text.isInfixOf` m) events)
            Tasty.HUnit.assertBool
                ("expected Fetching log in " ++ show events)
                (any (\(_, m) -> "Fetching https://example.com/secret.dhall" `Text.isInfixOf` m) events)
            Tasty.HUnit.assertBool
                ("header secret leaked in " ++ show events)
                (all (\(_, m) -> not ("topsecret" `Text.isInfixOf` m)) events)
        , loggingFlagsAreIndependent
        ]
  where
    runWithLogs dir flags code = do
        logRef <- IORef.newIORef []
        parsed <- Core.throws (Parser.exprFromText "(test)" code)
        let status =
                (Import.emptyStatus dir)
                    { Import._logFlags = flags
                    , Import._reportLog = \p m -> IORef.modifyIORef' logRef ((p, m) :)
                    }
        (resolved, status') <- State.runStateT (Import.loadWith parsed) status
        _ <- State.evalStateT (Import.typecheckLoaded parsed resolved) status'
        fmap reverse (IORef.readIORef logRef)

loggingFlagsAreIndependent :: TestTree
loggingFlagsAreIndependent =
    Tasty.HUnit.testCase "logging flags enable individual or all phases" $ do
        case execParserPure defaultPrefs parserInfoOptions [] of
            Success opts ->
                Tasty.HUnit.assertEqual "default" Import.defaultLogFlags (logFlags opts)
            other ->
                Tasty.HUnit.assertFailure ("expected success, got " <> showResult other)

        for_ ["-v", "--verbose"] $ \flag ->
            case execParserPure defaultPrefs parserInfoOptions [flag] of
                Success opts ->
                    Tasty.HUnit.assertEqual flag (Import.LogFlags True True True) (logFlags opts)
                other ->
                    Tasty.HUnit.assertFailure (flag <> " failed: " <> showResult other)

        case execParserPure defaultPrefs parserInfoOptions ["--log-import"] of
            Success opts ->
                Tasty.HUnit.assertEqual
                    "--log-import"
                    Import.defaultLogFlags { Import._logImport = True }
                    (logFlags opts)
            other ->
                Tasty.HUnit.assertFailure ("--log-import failed: " <> showResult other)

        case execParserPure defaultPrefs parserInfoOptions ["--log-typecheck"] of
            Success opts ->
                Tasty.HUnit.assertEqual
                    "--log-typecheck"
                    Import.defaultLogFlags { Import._logTypecheck = True }
                    (logFlags opts)
            other ->
                Tasty.HUnit.assertFailure ("--log-typecheck failed: " <> showResult other)

        for_ ["--log-nf", "--log-NF"] $ \flag ->
            case execParserPure defaultPrefs parserInfoOptions [flag] of
                Success opts ->
                    Tasty.HUnit.assertEqual
                        flag
                        Import.defaultLogFlags { Import._logNF = True }
                        (logFlags opts)
                other ->
                    Tasty.HUnit.assertFailure (flag <> " failed: " <> showResult other)

        case execParserPure defaultPrefs parserInfoOptions ["--log-import", "--log-nf"] of
            Success opts ->
                Tasty.HUnit.assertEqual
                    "combined flags"
                    (Import.LogFlags True False True)
                    (logFlags opts)
            other ->
                Tasty.HUnit.assertFailure ("combined flags failed: " <> showResult other)

        case execParserPure defaultPrefs parserInfoOptions ["--help"] of
            Failure failure -> do
                let (msg, _) = renderFailure failure "dhall"
                Tasty.HUnit.assertBool "usage should list -v,--verbose" ("-v,--verbose" `isInfix` msg)
                Tasty.HUnit.assertBool "usage should list --log-import" ("--log-import" `isInfix` msg)
                Tasty.HUnit.assertBool "usage should list --log-typecheck" ("--log-typecheck" `isInfix` msg)
                Tasty.HUnit.assertBool "usage should list --log-nf" ("--log-nf" `isInfix` msg)
            other ->
                Tasty.HUnit.assertFailure ("expected help failure, got " <> showResult other)
  where
    isInfix needle haystack = Text.isInfixOf (Text.pack needle) (Text.pack haystack)

    showResult Success{} = "Success"
    showResult Failure{} = "Failure"
    showResult CompletionInvoked{} = "CompletionInvoked"
