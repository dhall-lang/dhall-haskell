{-# LANGUAGE CPP #-}

module Main (main) where

import System.FilePath ((</>), takeDirectory)

import qualified GHC.IO.Encoding
import qualified System.Directory
import qualified System.Environment
import qualified System.IO
import qualified Test.DocTest
import qualified Test.Mockery.Directory

main :: IO ()
main = do
    GHC.IO.Encoding.setLocaleEncoding System.IO.utf8
    args <- System.Environment.getArgs
    pwd <- System.Directory.getCurrentDirectory
    prefix <- System.Directory.makeAbsolute pwd
    let src = prefix </> "src"

    System.Environment.setEnv "XDG_CACHE_HOME" (pwd </> ".cache")

    Test.Mockery.Directory.inTempDirectory $ do
        writeFile "makeBools.dhall" "λ(n : Bool) → [ n && True, n && False, n || True, n || False ]"
        writeFile "bool1" "True"
        writeFile "bool2" "False"
        writeFile "both" "./bool1 && ./bool2"
        writeFile "file2" "./file1"
        writeFile "file1" "./file2"
        writeFile "simon.dhall" $ unlines
          [ "let Name = Text"
          , "let Font = < Arial | `Comic Sans` | Helvetica | `Times New Roman` >"
          , "let Person = { name : Name, favoriteFont : Font }"
          , "in  { name = \"Simon\", favoriteFont = Font.`Comic Sans` } : Person"
          ]

        -- Alex and Happy write Lexer.hs and Grammar.hs into the build
        -- directory, next to the library's .hi files.  Doctest compiles the
        -- sources under @src@ as home modules, so the generated files have to
        -- be on the include path.  The include path must not be the build
        -- directory itself: GHC 8.10 then loads those .hi files and the
        -- examples can no longer see unexported names.
        exe <- System.Environment.getExecutablePath
        generated <- generatedInclude (takeDirectory exe)
        parserSrc <- isolatedParserSources generated

        Test.DocTest.doctest $
            [ "-DWITH_HTTP"
            , "-DUSE_HTTP_CLIENT_TLS"
            , "--fast"
            ] <> args <>
            [ prefix </> "ghc-src"

            -- Unfortunately we cannot target the entire @src@ directory.
            -- The reason is that src/Dhall/Version.hs depends on
            -- the generated Paths_dhall module which is "out-of-scope"
            -- when running the testsuite with cabal v1-test.
            -- Instead, we target a selection of modules whose combined module
            -- dependency tree covers all modules that contain doctests.

            -- , src
            , "-i" <> src
            , "-i" <> parserSrc
#if __GLASGOW_HASKELL__ >= 806
            , src </> "Dhall/Deriving.hs"
#endif
            , src </> "Dhall/Tags.hs"
            , src </> "Dhall/Tutorial.hs"
            ]

-- | Directory that contains @Dhall/Parser/Grammar.hs@, walking up from the
-- test executable the way both Stack and Cabal lay out a package build.
generatedInclude :: FilePath -> IO FilePath
generatedInclude = go
  where
    go dir = do
        let candidates = [dir, dir </> "build"]
        found <- firstExisting candidates
        case found of
            Just include -> return include
            Nothing
                | parent == dir ->
                    fail "Could not find generated Dhall/Parser/Grammar.hs"
                | otherwise ->
                    go parent
              where
                parent = takeDirectory dir

    firstExisting [] = return Nothing
    firstExisting (dir : rest) = do
        exists <- System.Directory.doesFileExist
            (dir </> "Dhall" </> "Parser" </> "Grammar.hs")
        if exists then return (Just dir) else firstExisting rest

-- | Copy the generated parser modules into a directory that contains nothing
-- else, and return that directory.
isolatedParserSources :: FilePath -> IO FilePath
isolatedParserSources buildDir = do
    let dest = "dhall-parser-src" </> "Dhall" </> "Parser"
    System.Directory.createDirectoryIfMissing True dest
    System.Directory.copyFile
        (buildDir </> "Dhall" </> "Parser" </> "Grammar.hs")
        (dest </> "Grammar.hs")
    System.Directory.copyFile
        (buildDir </> "Dhall" </> "Parser" </> "Lexer.hs")
        (dest </> "Lexer.hs")
    System.Directory.makeAbsolute "dhall-parser-src"
