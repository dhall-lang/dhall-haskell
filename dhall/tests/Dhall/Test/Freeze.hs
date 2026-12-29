{-# LANGUAGE OverloadedStrings #-}

module Dhall.Test.Freeze where

import Control.Exception (bracket)
import Data.Text    (Text)
import Data.Void    (Void)
import Dhall.Freeze (Intent (..), Scope (..))
import System.FilePath ((</>))
import Test.Tasty   (TestTree)

import qualified Data.Text        as Text
import qualified Data.Text.IO     as Text.IO
import qualified Control.Monad.Trans.State.Strict as State
import qualified Dhall.Core       as Core
import qualified Dhall.Freeze     as Freeze
import qualified Dhall.Import     as Import
import qualified Dhall.Parser     as Parser
import qualified Dhall.Test.Util  as Test.Util
import qualified System.Directory as Directory
import qualified System.Environment as Environment
import qualified System.IO.Temp   as Temp
import qualified Test.Tasty       as Tasty
import qualified Test.Tasty.HUnit as Tasty.HUnit
import qualified Turtle

freezeDirectoryCached :: FilePath
freezeDirectoryCached = "./tests/freeze/cached"

freezeDirectorySecure :: FilePath
freezeDirectorySecure = "./tests/freeze/secure"

getTests :: IO TestTree
getTests = do
    freezeCachedTests <- Test.Util.discover (Turtle.chars <* "A.dhall")
        (freezeTest freezeDirectoryCached Cache)
        (Turtle.lstree freezeDirectoryCached)
    freezeSecureTests <- Test.Util.discover (Turtle.chars <* "A.dhall")
        (freezeTest freezeDirectorySecure Secure)
        (Turtle.lstree freezeDirectorySecure)

    let testTree = Tasty.testGroup "freeze tests"
            [ Tasty.testGroup "cached" [freezeCachedTests]
            , Tasty.testGroup "secure" [freezeSecureTests]
            , Tasty.HUnit.testCase
                "freeze --cache preserves as Location results"
                freezeCachePreservesLocationTest
            , Tasty.HUnit.testCase
                "freeze after a shared diamond load keeps both uses"
                freezeSharedDiamondTest
            ]

    return testTree

freezeTest :: FilePath -> Intent -> Text -> TestTree
freezeTest dir intent prefix =
    Tasty.HUnit.testCase (Text.unpack prefix) $ do
        let inputFile  = Text.unpack (prefix <> "A.dhall")
        let outputFile = Text.unpack (prefix <> "B.dhall")

        inputText <- Text.IO.readFile inputFile

        parsedInput <- Core.throws (Parser.exprFromText mempty inputText)

        actualExpression <- Freeze.freezeExpression dir AllImports intent parsedInput

        let actualText = Core.pretty actualExpression <> "\n"

        expectedText <- Text.IO.readFile outputFile

        let message = "The linted expression did not match the expected output"

        Tasty.HUnit.assertEqual message expectedText actualText

freezeCachePreservesLocationTest :: IO ()
freezeCachePreservesLocationTest =
    Temp.withSystemTempDirectory "dhall-freeze-location-cache" $ \cacheDir ->
        Temp.withSystemTempDirectory "dhall-freeze-location-src" $ \dir -> do
            originalCache <- Environment.lookupEnv "XDG_CACHE_HOME"
            let restore =
                    maybe
                        (Environment.unsetEnv "XDG_CACHE_HOME")
                        (Environment.setEnv "XDG_CACHE_HOME")
                        originalCache
            bracket
                (Environment.setEnv "XDG_CACHE_HOME" cacheDir)
                (const restore)
                $ \_ -> do
                    Text.IO.writeFile (dir </> "here.dhall") "True\n"
                    parsed <-
                        Core.throws
                            (Parser.exprFromText "(test)" "./here.dhall as Location\n")

                    original <-
                        Import.loadRelativeTo dir Import.UseSemanticCache parsed
                    frozen <- Freeze.freezeExpression dir AllImports Cache parsed
                    frozenLoaded <-
                        Import.loadRelativeTo dir Import.UseSemanticCache frozen

                    Tasty.HUnit.assertEqual
                        "freeze --cache must preserve the evaluated as Location result"
                        ( Core.normalize (Core.denote original) :: Core.Expr Void Void )
                        ( Core.normalize (Core.denote frozenLoaded) :: Core.Expr Void Void )

                    Tasty.HUnit.assertBool
                        "freeze --cache must not rewrite as Location as missing ? original"
                        (not ("missing" `Text.isInfixOf` Core.pretty frozen))

                    Directory.removeFile (dir </> "here.dhall")

-- | Freeze hashes a diamond after 'loadWithShared'.  The written hash must
--   match the integrity hash of the retained twin.
freezeSharedDiamondTest :: IO ()
freezeSharedDiamondTest =
    Temp.withSystemTempDirectory "dhall-freeze-shared-cache" $ \cacheDir ->
        Temp.withSystemTempDirectory "dhall-freeze-shared-src" $ \dir -> do
            originalCache <- Environment.lookupEnv "XDG_CACHE_HOME"
            let restore =
                    maybe
                        (Environment.unsetEnv "XDG_CACHE_HOME")
                        (Environment.setEnv "XDG_CACHE_HOME")
                        originalCache
            bracket
                (Environment.setEnv "XDG_CACHE_HOME" cacheDir)
                (const restore)
                $ \_ -> do
                    Text.IO.writeFile (dir </> "leaf.dhall") "1\n"
                    Text.IO.writeFile (dir </> "mid.dhall") "./leaf.dhall\n"
                    Text.IO.writeFile
                        (dir </> "root.dhall")
                        "{ a = ./mid.dhall, b = ./mid.dhall }\n"
                    parsed <-
                        Core.throws
                            (Parser.exprFromText "(test)" "./root.dhall\n")
                    let status0 =
                            (Import.emptyStatus dir)
                                { Import._semanticCacheMode =
                                    Import.IgnoreSemanticCache
                                }
                    (_, status1) <-
                        State.runStateT (Import.loadWithShared parsed) status0
                    root <-
                        case Import.singleCodeImport parsed of
                            Just import_ ->
                                pure import_
                            Nothing ->
                                Tasty.HUnit.assertFailure
                                    "root expression is not a single import"
                    maybeSemantics <-
                        Import.lookupCachedImportSemantics status1 root
                    importSemantics <-
                        case maybeSemantics of
                            Just sem ->
                                pure sem
                            Nothing ->
                                Tasty.HUnit.assertFailure
                                    "root import was not cached"
                    expectedNF <-
                        Import.alphaBetaNormalForIntegrityHash
                            status1
                            Nothing
                            root
                            importSemantics
                    frozen <- Freeze.freezeExpression dir AllImports Secure parsed
                    frozenImport <-
                        case Import.singleCodeImport frozen of
                            Just import_ ->
                                pure import_
                            Nothing ->
                                Tasty.HUnit.assertFailure
                                    "frozen expression is not a single import"
                    case Core.hash (Core.importHashed frozenImport) of
                        Just actual ->
                            actual
                                Tasty.HUnit.@?= Import.hashExpression expectedNF
                        Nothing ->
                            Tasty.HUnit.assertFailure
                                "freeze should write an integrity hash"
