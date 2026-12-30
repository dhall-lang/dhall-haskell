{-| This module contains the top-level entrypoint and options parsing for the
    @dhall@ executable
-}

{-# LANGUAGE ApplicativeDo     #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NamedFieldPuns    #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}
{-# LANGUAGE TypeApplications  #-}

module Dhall.Main
    ( -- * Options
      Options(..)
    , Mode(..)
    , ResolveMode(..)
    , parseOptions
    , parserInfoOptions

      -- * Execution
    , Dhall.Main.command
    , main
    ) where

import Control.Applicative (optional, (<|>))
import Control.DeepSeq     (force)
import Control.Exception   (Handler (..), SomeException, fromException, toException)
import Control.Monad       (when)
import Data.Char           (isPrint)
import Data.Foldable       (for_)
import Data.Int            (Int64)
import Data.List.NonEmpty  (NonEmpty (..), nonEmpty)
import Data.Maybe          (fromMaybe, isJust)
import Data.Monoid         (Endo (..))
import Data.Text           (Text)
import Data.Void           (Void)
import Dhall.Bounded
    ( Bound (..)
    , WorkLimit (..)
    , prettyBounded
    , runLimited
    , withAllocationLimit
    )
import qualified Dhall.Bounded as Bounded
import Dhall.Freeze        (Intent (..), Scope (..))
import Dhall.Import
    ( Depends (..)
    , Imported (..)
    , MissingImports (..)
    , RemoteImportMode (..)
    , SemanticCacheMode (..)
    , _logFlags
    , _parserImplementation
    , _importErrorMode
    , _keepVerifiedSource
    , _collectedImportErrors
    , CollectedImportError (..)
    , ImportErrorMode (..)
    )
import Dhall.Parser        (ParserImplementation (..), Src, SourcedException (..))
import Dhall.Package       (PackagingMode (..), writePackage)
import Dhall.Pretty
    ( Ann
    , CharacterSet (..)
    , annToAnsiStyle
    , detectCharacterSet
    )
import Dhall.Schemas       (Schemas (..))
import Dhall.TypeCheck     (Censored (..), DetailedTypeError (..), TypeError)
import Dhall.Version       (dhallVersionString)
import Lens.Micro          (set)
import Options.Applicative (Parser, ParserInfo)
import Prettyprinter       (Doc)
import GHC.Show            (showLitChar)
import System.Exit         (ExitCode, exitFailure)
import System.IO           (Handle)

import Dhall.Core
    ( Expr (Annot)
    , Import (..)
    , ImportHashed (..)
    , ImportType (..)
    , URL (..)
    , pretty
    )
import Dhall.Util
    ( Censor (..)
    , CheckFailed (..)
    , Header (..)
    , Input (..)
    , Output (..)
    , OutputMode (..)
    , Transitivity (..)
    , handleMultipleChecksFailed
    )

import qualified Codec.CBOR.JSON
import qualified Codec.CBOR.Read
import qualified Codec.CBOR.Write
import qualified Control.Exception
import qualified Control.Monad.Trans.State.Strict   as State
import qualified Data.Aeson
import qualified Data.Aeson.Encode.Pretty
import qualified Data.ByteString.Lazy
import qualified Data.ByteString.Lazy.Char8
import qualified Data.Map
import qualified Data.Text
import qualified Data.Text.IO
import qualified Dhall
import qualified Dhall.Binary
import qualified Dhall.Core
import qualified Dhall.Diff
import qualified Dhall.DirectoryTree                as DirectoryTree
import qualified Dhall.Format
import qualified Dhall.Freeze
import qualified Dhall.Import
import qualified Dhall.Import.Types
import qualified Dhall.Lint
import qualified Dhall.Map
import qualified Dhall.Package
import qualified Dhall.Pretty
import Dhall.Pretty.Internal (ChooseCharacterSet(..), chooseCharsetOrUseDefault)        
import qualified Dhall.Repl
import qualified Dhall.Schemas
import qualified Dhall.Tags
import qualified Dhall.TypeCheck
import qualified Dhall.Util
import qualified GHC.IO.Encoding
import qualified Options.Applicative
import qualified Prettyprinter                      as Pretty
import qualified Prettyprinter.Render.String        as Pretty.String
import qualified Prettyprinter.Render.Terminal      as Pretty
import qualified Prettyprinter.Render.Text          as Pretty.Text
import qualified System.AtomicWrite.Writer.LazyText as AtomicWrite.LazyText
import qualified System.Console.ANSI
import qualified System.Exit                        as Exit
import qualified System.FilePath
import qualified System.IO
import qualified Text.Pretty.Simple

-- | When @--explain@ is enabled, rewrite nested import failures so embedded
-- type errors use 'DetailedTypeError'.
explainNestedImportErrors :: SomeException -> SomeException
explainNestedImportErrors e =
    case fromException @MissingImports e of
        Just (MissingImports es) ->
            toException (MissingImports (map explainNestedImportErrors es))
        Nothing ->
            case fromException @(Imported (TypeError Src Void)) e of
                Just (Imported ps err) ->
                    toException (Imported ps (DetailedTypeError err))
                Nothing ->
                    case fromException @(SourcedException MissingImports) e of
                        Just (SourcedException src (MissingImports es)) ->
                            toException
                                ( SourcedException src
                                    (MissingImports (map explainNestedImportErrors es))
                                )
                        _ -> e

-- | Top-level program options
data Options = Options
    { mode               :: Mode
    , explain            :: Bool
    , plain              :: Bool
    , chosenCharacterSet :: ChooseCharacterSet
    , censor             :: Censor
    , remoteImportMode   :: RemoteImportMode
    , logFlags           :: Dhall.Import.Types.LogFlags
    , parserImplementation :: ParserImplementation
    , maxOutputSize      :: Maybe Int
    , maxAllocation      :: Maybe Int64
    , maxEvaluationTime  :: Maybe Int
    , cse                :: Maybe Dhall.Core.CSEOptions
    }

-- | The subcommands for the @dhall@ executable
data Mode
    = Default
          { file :: Input
          , output :: Output
          , annotate :: Bool
          , alpha :: Bool
          , semanticCacheMode :: SemanticCacheMode
          , version :: Bool
          }
    | Version
    | Resolve
          { file :: Input
          , resolveMode :: Maybe ResolveMode
          , semanticCacheMode :: SemanticCacheMode
          }
    | Type
          { file :: Input
          , quiet :: Bool
          , semanticCacheMode :: SemanticCacheMode
          }
    | Normalize { file :: Input , alpha :: Bool }
    | Repl
    | Format { deprecatedInPlace :: Bool, transitivity :: Transitivity, outputMode :: OutputMode, inputs :: NonEmpty Input }
    | Freeze { deprecatedInPlace :: Bool, transitivity :: Transitivity, all_ :: Bool, cache :: Bool, outputMode :: OutputMode, inputs :: NonEmpty Input }
    | Hash { file :: Input, cache :: Bool }
    | Diff { expr1 :: Text, expr2 :: Text }
    | Lint { deprecatedInPlace :: Bool, transitivity :: Transitivity, outputMode :: OutputMode, inputs :: NonEmpty Input }
    | Tags
          { input :: Input
          , output :: Output
          , suffixes :: Maybe [Text]
          , followSymlinks :: Bool
          }
    | Encode { file :: Input, json :: Bool }
    | Decode { file :: Input, json :: Bool, quiet :: Bool }
    | Text { file :: Input, output :: Output }
    | DirectoryTree { directoryTreeOptions :: DirectoryTree.DirectoryTreeOptions, file :: Input, path :: FilePath }
    | Schemas { file :: Input, outputMode :: OutputMode, schemas :: Text }
    | SyntaxTree { file :: Input, noted :: Bool }
    | Package
        { packageOptions :: Endo Dhall.Package.Options
        , packageFiles :: NonEmpty FilePath
        }

-- | Describe an input source for log messages
describeInput :: Input -> Data.Text.Text
describeInput StandardInput = "STDIN"
describeInput (InputFile path) = Data.Text.pack path

-- | This specifies how to resolve transitive dependencies
data ResolveMode
    = Dot
    -- ^ Generate a DOT file for @graphviz@
    | ListTransitiveDependencies
    -- ^ List all transitive dependencies as text, one per line
    | ListImmediateDependencies
    -- ^ List immediate dependencies as text, one per line

-- | Groups of subcommands
data Group
    = Manipulate
    | Generate
    | Interpret
    | Convert
    | Miscellaneous
    | Debugging

groupDescription :: Group -> String
groupDescription group = case group of
    Manipulate -> "Manipulate Dhall code"
    Generate -> "Generate other formats from Dhall"
    Interpret -> "Interpret Dhall"
    Convert -> "Convert Dhall to and from its binary representation"
    Miscellaneous -> "Miscellaneous"
    Debugging -> "Debugging this interpreter"

-- | `Parser` for the `Options` type
parseOptions :: Parser Options
parseOptions =
        Options
    <$> parseMode
    <*> switch "explain" "Explain error messages in more detail"
    <*> switch "plain" "Disable syntax highlighting"
    <*> parseCharacterSet
    <*> parseCensor
    <*> parseRemoteImportMode
    <*> parseLogFlags
    <*> parseParserImplementation
    <*> parseMaxOutputSize
    <*> parseMaxAllocation
    <*> parseMaxEvaluationTime
    <*> parseCSE
  where
    switch name description =
        Options.Applicative.switch
            (   Options.Applicative.long name
            <>  Options.Applicative.help description
            )

    parseByteLimit :: Read a => String -> String -> Parser (Maybe a)
    parseByteLimit name description =
        optional
            ( Options.Applicative.option
                Options.Applicative.auto
                (   Options.Applicative.long name
                <>  Options.Applicative.metavar "BYTES"
                <>  Options.Applicative.help description
                )
            )

    parseMaxOutputSize =
        parseByteLimit
            "max-output-size"
            "Truncate rendered output after this many UTF-8 bytes (dhall, type, normalize, resolve, decode, and repl)"

    parseMaxAllocation =
        parseByteLimit
            "max-allocation"
            "Stop evaluation after it allocates this many bytes (dhall, type, normalize, and repl)"

    parseMaxEvaluationTime =
        optional
            ( Options.Applicative.option
                Options.Applicative.auto
                (   Options.Applicative.long "max-evaluation-time"
                <>  Options.Applicative.metavar "SECONDS"
                <>  Options.Applicative.help
                        "Stop type-checking, normalization, and rendering after this many seconds (dhall, type, normalize, resolve, decode, and repl). Import resolution is not included"
                )
            )

    parseCSE =
        makeCSEOptions
            <$> switch "cse" "Eliminate common subexpressions in rendered output"
            <*> Options.Applicative.optional
                ( Options.Applicative.option
                    Options.Applicative.auto
                    (   Options.Applicative.long "cse-min-size"
                    <>  Options.Applicative.metavar "NODES"
                    <>  Options.Applicative.help
                            "Minimum size to hoist with --cse (expression nodes, union alternatives, or the printed length of a text or bytes literal)"
                    )
                )
      where
        makeCSEOptions enabled minSize
            | enabled =
                Just
                    Dhall.Core.defaultCSEOptions
                        { Dhall.Core.cseMinNodes =
                            fromMaybe
                                (Dhall.Core.cseMinNodes Dhall.Core.defaultCSEOptions)
                                minSize
                        }
            | otherwise =
                Nothing

    parseCensor = fmap f (switch "censor" "Hide source code in error messages")
      where
        f True  = Censor
        f False = NoCensor

    parseParserImplementation =
        fmap
            (\useMegaparsec ->
                if useMegaparsec then MegaparsecParser else HappyParser
            )
            (switch
                "megaparsec"
                "Parse with the legacy Megaparsec parser instead of the Happy parser. Also skips the Alex lexer. Applies to the input file and every imported file"
            )

    parseRemoteImportMode =
        fmap
            (\noRemote ->
                if noRemote then RejectRemoteImports else AllowRemoteImports
            )
            (switch
                "no-remote"
                "Reject http and https imports (code, as Text, and as Bytes), including integrity-checked cache hits. as Location, local files, and env imports are unchanged"
            )

    parseLogFlags =
            combine
        <$> Options.Applicative.switch
                (   Options.Applicative.short 'v'
                <>  Options.Applicative.long "verbose"
                <>  Options.Applicative.help "Log import resolution, type-checking, and normalization progress to stderr"
                )
        <*> switch "log-import" "Log import resolution progress to stderr"
        <*> switch "log-typecheck" "Log type-checking progress to stderr"
        <*> (   Options.Applicative.flag' True
                    (   Options.Applicative.long "log-nf"
                    <>  Options.Applicative.help "Log normalization progress to stderr"
                    )
            <|> Options.Applicative.flag' True
                    (   Options.Applicative.long "log-NF"
                    <>  Options.Applicative.internal
                    )
            <|> pure False
            )
      where
        combine verbose logImp logTc logNf = Dhall.Import.Types.LogFlags
            { Dhall.Import.Types._logImport = verbose || logImp
            , Dhall.Import.Types._logTypecheck = verbose || logTc
            , Dhall.Import.Types._logNF = verbose || logNf
            }

    parseCharacterSet =
            Options.Applicative.flag'
                (Specify Unicode)
                (   Options.Applicative.long "unicode"
                <>  Options.Applicative.help "Format code using only Unicode syntax"
                )
        <|> Options.Applicative.flag'
                (Specify ASCII)
                (   Options.Applicative.long "ascii"
                <>  Options.Applicative.help "Format code using only ASCII syntax"
                )
        <|> pure AutoInferCharSet

subcommand :: Group -> String -> String -> Parser a -> Parser a
subcommand group name description parser =
    Options.Applicative.hsubparser
        (   Options.Applicative.command name parserInfo
        <>  Options.Applicative.metavar name
        <>  Options.Applicative.commandGroup (groupDescription group)
        )
  where
    parserInfo =
        Options.Applicative.info parser
            (   Options.Applicative.fullDesc
            <>  Options.Applicative.progDesc description
            )

parseMode :: Parser Mode
parseMode =
        subcommand
            Manipulate
            "format"
            "Standard code formatter for the Dhall language"
            (Format <$> deprecatedInPlace <*> parseTransitiveSwitch <*> parseCheck "formatted" <*> parseFiles)
    <|> subcommand
            Manipulate
            "freeze"
            "Add integrity checks to remote import statements of an expression"
            (Freeze <$> deprecatedInPlace <*> parseTransitiveSwitch <*> parseAllFlag <*> parseCacheFlag <*> parseCheck "frozen" <*> parseFiles)
    <|> subcommand
            Manipulate
            "lint"
            "Improve Dhall code by using newer language features and removing dead code"
            (Lint <$> deprecatedInPlace <*> parseTransitiveSwitch <*> parseCheck "linted" <*> parseFiles)
    <|> subcommand
            Manipulate
            "rewrite-with-schemas"
            "Simplify Dhall code using a schemas record"
            (Dhall.Main.Schemas <$> parseInplaceNonTransitive <*> parseCheck "rewritten" <*> parseSchemasRecord)
    <|> subcommand
            Generate
            "text"
            "Render a Dhall expression that evaluates to a Text literal"
            (Text <$> parseFile <*> parseOutput)
    <|> subcommand
            Generate
            "to-directory-tree"
            "Convert nested records of Text literals into a directory tree"
            (DirectoryTree <$> parseDirectoryTreeOptions <*> parseFile <*> parseDirectoryTreeOutput)
    <|> subcommand
            Interpret
            "resolve"
            "Resolve an expression's imports (import-free, not necessarily β-normal)"
            (Resolve <$> parseFile <*> parseResolveMode <*> parseSemanticCacheMode)
    <|> subcommand
            Interpret
            "type"
            "Infer an expression's type (after resolving imports; types may reflect unreduced lets)"
            (Type <$> parseFile <*> parseQuiet <*> parseSemanticCacheMode)
    <|> subcommand
            Interpret
            "normalize"
            "Normalize an expression"
            (Normalize <$> parseFile <*> parseAlpha)
    <|> subcommand
            Convert
            "encode"
            "Encode a Dhall expression to binary"
            (Encode <$> parseFile <*> parseJSONFlag)
    <|> subcommand
            Convert
            "decode"
            "Decode a Dhall expression from binary"
            (Decode <$> parseFile <*> parseJSONFlag <*> parseQuiet)
    <|> subcommand
            Miscellaneous
            "repl"
            "Interpret expressions in a REPL"
            (pure Repl)
    <|> subcommand
            Miscellaneous
            "diff"
            "Render the difference between the normal form of two expressions"
            (Diff <$> argument "expr1" <*> argument "expr2")
    <|> subcommand
            Miscellaneous
            "hash"
            "Compute semantic hashes for Dhall expressions"
            (Hash <$> parseFile <*> parseCache)
    <|> subcommand
            Miscellaneous
            "package"
            "Create a package.dhall referencing the provided paths"
            (Package <$> parsePackageOptions <*> parsePackageFiles)
    <|> subcommand
            Miscellaneous
            "tags"
            "Generate etags file"
            (Tags <$> parseInput <*> parseTagsOutput <*> parseSuffixes <*> parseFollowSymlinks)
    <|> subcommand
            Miscellaneous
            "version"
            "Display version"
            (pure Version)
    <|> subcommand
            Debugging
            "haskell-syntax-tree"
            "Output the parsed syntax tree (for debugging)"
            (SyntaxTree <$> parseFile <*> parseNoted)
    <|> (   Default
        <$> parseFile
        <*> parseOutput
        <*> parseAnnotate
        <*> parseAlpha
        <*> parseSemanticCacheMode
        <*> parseVersion
        )
  where
    deprecatedInPlace =
        Options.Applicative.switch
            (   Options.Applicative.long "inplace"
            <>  Options.Applicative.internal -- completely hidden from help
            )

    argument =
            fmap Data.Text.pack
        .   Options.Applicative.strArgument
        .   Options.Applicative.metavar

    parseFile = fmap f (optional p)
      where
        f  Nothing    = StandardInput
        f (Just file) = InputFile file

        p = Options.Applicative.strOption
                (   Options.Applicative.long "file"
                <>  Options.Applicative.help "Read expression from a file instead of standard input"
                <>  Options.Applicative.metavar "FILE"
                <>  Options.Applicative.action "file"
                )

    parseFiles = fmap f (Options.Applicative.many p)
      where
        -- Parse explicit stdin in the input filepaths
        parseStdin inputs
            | InputFile "-" `elem` inputs = StandardInput : filter (/= InputFile "-") inputs
            | otherwise = inputs

        f = fromMaybe (pure StandardInput) . nonEmpty . parseStdin . fmap InputFile

        p = Options.Applicative.strArgument
                (   Options.Applicative.help "Read expression from files instead of standard input"
                <>  Options.Applicative.metavar "FILES"
                <>  Options.Applicative.action "file"
                )

    parseOutput = fmap f (optional p)
      where
        f Nothing = StandardOutput
        f (Just file) = OutputFile file

        p = Options.Applicative.strOption
                (   Options.Applicative.long "output"
                <>  Options.Applicative.help "Write result to a file instead of standard output"
                <>  Options.Applicative.metavar "FILE"
                <>  Options.Applicative.action "file"
                )

    parseAlpha =
        Options.Applicative.switch
            (   Options.Applicative.long "alpha"
            <>  Options.Applicative.help "α-normalize expression"
            )

    parseAnnotate =
        Options.Applicative.switch
            (   Options.Applicative.long "annotate"
            <>  Options.Applicative.help "Add a type annotation to the output"
            )

    parseSemanticCacheMode =
        Options.Applicative.flag
            UseSemanticCache
            IgnoreSemanticCache
            (   Options.Applicative.long "no-cache"
            <>  Options.Applicative.help
                  "Skip semantic-cache reads for hash-protected imports. Verified products are still written, and the ordinary-code disk cache is still used"
            )

    parseVersion =
        Options.Applicative.switch
            (   Options.Applicative.long "version"
            <>  Options.Applicative.help "Display version"
            )

    parseResolveMode =
          Options.Applicative.flag' (Just Dot)
              (   Options.Applicative.long "dot"
              <>  Options.Applicative.help
                    "Output import dependency graph in dot format"
              )
        <|>
          Options.Applicative.flag' (Just ListImmediateDependencies)
              (   Options.Applicative.long "immediate-dependencies"
              <>  Options.Applicative.help
                    "List immediate import dependencies"
              )
        <|>
          Options.Applicative.flag' (Just ListTransitiveDependencies)
              (   Options.Applicative.long "transitive-dependencies"
              <>  Options.Applicative.help
                    "List transitive import dependencies in post-order"
              )
        <|> pure Nothing

    parseQuiet =
        Options.Applicative.switch
            (   Options.Applicative.long "quiet"
            <>  Options.Applicative.help "Don't print the result"
            )

    parseInplace =
        Options.Applicative.strOption
            (   Options.Applicative.long "inplace"
            <>  Options.Applicative.help "Modify the specified file in-place"
            <>  Options.Applicative.metavar "FILE"
            <>  Options.Applicative.action "file"
            )

    parseTransitiveSwitch = Options.Applicative.flag NonTransitive Transitive
        (   Options.Applicative.long "transitive"
        <>  Options.Applicative.help "Modify the input and its transitive relative imports in-place"
        )

    parseInplaceNonTransitive =
            fmap InputFile parseInplace
        <|> pure StandardInput

    parseInput = fmap f (optional p)
      where
        f  Nothing    = StandardInput
        f (Just path) = InputFile path

        p = Options.Applicative.strOption
            (   Options.Applicative.long "path"
            <>  Options.Applicative.help "Index all files in path recursively. Will get list of files from STDIN if omitted."
            <>  Options.Applicative.metavar "PATH"
            <>  Options.Applicative.action "file"
            <>  Options.Applicative.action "directory"
            )

    parseTagsOutput = fmap f (optional p)
      where
        f  Nothing    = OutputFile "tags"
        f (Just file) = OutputFile file

        p = Options.Applicative.strOption
            (   Options.Applicative.long "output"
            <>  Options.Applicative.help "The name of the file that the tags are written to. Defaults to \"tags\""
            <>  Options.Applicative.metavar "FILENAME"
            <>  Options.Applicative.action "file"
            )

    parseSuffixes = fmap f (optional p)
      where
        f  Nothing    = Just [".dhall"]
        f (Just "")   = Nothing
        f (Just line) = Just (Data.Text.splitOn " " line)

        p = Options.Applicative.strOption
            (   Options.Applicative.long "suffixes"
            <>  Options.Applicative.help "Index only files with suffixes. \"\" to index all files."
            <>  Options.Applicative.metavar "SUFFIXES"
            )

    parseFollowSymlinks =
        Options.Applicative.switch
        (   Options.Applicative.long "follow-symlinks"
        <>  Options.Applicative.help "Follow symlinks when recursing directories"
        )

    parseJSONFlag =
        Options.Applicative.switch
        (   Options.Applicative.long "json"
        <>  Options.Applicative.help "Use JSON representation of CBOR"
        )

    parseAllFlag =
        Options.Applicative.switch
        (   Options.Applicative.long "all"
        <>  Options.Applicative.help "Add integrity checks to all imports (not just remote imports) except for missing imports"
        )

    parseCacheFlag =
        Options.Applicative.switch
        (   Options.Applicative.long "cache"
        <>  Options.Applicative.help "Add fallback unprotected imports when using integrity checks purely for caching purposes"
        )

    parseCheck processed = fmap adapt switch
      where
        adapt True  = Check
        adapt False = Write

        switch =
            Options.Applicative.switch
            (   Options.Applicative.long "check"
            <>  Options.Applicative.help ("Only check if the input is " <> processed)
            )

    parseSchemasRecord =
        Options.Applicative.strOption
            (   Options.Applicative.long "schemas"
            <>  Options.Applicative.help "A record of schemas"
            <>  Options.Applicative.metavar "EXPR"
            )

    parseDirectoryTreeOptions = DirectoryTree.DirectoryTreeOptions
        <$> Options.Applicative.switch
            (   Options.Applicative.long "allow-absolute-paths"
            <>  Options.Applicative.help "Whether to allow absolute file paths"
            )
        <*> Options.Applicative.switch
            (   Options.Applicative.long "allow-parent-directory"
            <>  Options.Applicative.help "Whether to allow references to the parent directory (\"..\") in file paths"
            )
        <*> Options.Applicative.switch
            (   Options.Applicative.long "allow-path-separators"
            <>  Options.Applicative.help "Whether to allow path separators in file names"
            )

    parseDirectoryTreeOutput =
        Options.Applicative.strOption
            (   Options.Applicative.long "output"
            <>  Options.Applicative.help "The destination path to create"
            <>  Options.Applicative.metavar "PATH"
            <>  Options.Applicative.action "directory"
            )

    parseNoted =
        Options.Applicative.switch
            (   Options.Applicative.long "noted"
            <>  Options.Applicative.help "Print `Note` constructors"
            )

    parseCache =
        Options.Applicative.switch
            (   Options.Applicative.long "cache"
            <>  Options.Applicative.help "Cache the hashed expression"
            )

    parsePackageOptions :: Parser (Endo Dhall.Package.Options)
    parsePackageOptions = do
        packageMode <- (optional . Options.Applicative.flag' RecursiveSubpackages)
            ( Options.Applicative.short 'r'
            <> Options.Applicative.long "recursive"
            <> Options.Applicative.help "Create packages for all subdirectories first."
            )

        packageFileName <- (optional . Options.Applicative.strOption)
                (   Options.Applicative.long "name"
                <>  Options.Applicative.help "The filename of the package"
                <>  Options.Applicative.metavar "NAME"
                <>  Options.Applicative.action "file"
                )

        pure $
            maybe mempty (Endo . set Dhall.Package.packagingMode) packageMode <>
            maybe mempty (Endo . set Dhall.Package.packageFileName) packageFileName

    parsePackageFiles = (:|) <$> p <*> Options.Applicative.many p
      where
        p = Options.Applicative.strArgument
                (   Options.Applicative.help "Paths that may either point to files or directories. If the latter is the case all *.dhall files in the directory will be included."
                <>  Options.Applicative.metavar "PATH"
                <>  Options.Applicative.action "file"
                )

-- | `ParserInfo` for the `Options` type
parserInfoOptions :: ParserInfo Options
parserInfoOptions =
    Options.Applicative.info
        (Options.Applicative.helper <*> parseOptions)
        (   Options.Applicative.progDesc "Interpreter for the Dhall language"
        <>  Options.Applicative.fullDesc
        )

noHeaders :: Import -> Import
noHeaders
    (Import { importHashed = ImportHashed { importType = Remote URL{ .. }, ..}, .. }) =
    Import { importHashed = ImportHashed { importType = Remote URL{ headers = Nothing, .. }, .. }, .. }
noHeaders i =
    i

-- | Convert a second count from the CLI into microseconds for 'threadDelay'.
secondsToMicros :: Int -> Int
secondsToMicros seconds
    | seconds <= 0 = 0
    | otherwise =
        let micros = toInteger seconds * 1000000
        in if micros > toInteger (maxBound :: Int)
            then maxBound
            else fromInteger micros

-- | Run the command specified by the `Options` type
command :: Options -> IO ()
command (Options {..}) = do
    GHC.IO.Encoding.setLocaleEncoding System.IO.utf8

    let rootDirectory = \case
            InputFile f   -> System.FilePath.takeDirectory f
            StandardInput -> "."

    let toStatus = Dhall.Import.emptyStatus . rootDirectory

    let dieOnImportErrors errs = case errs of
            [] -> return ()
            _ -> do
                for_ errs $ \CollectedImportError { collectedErrors, collectedSrc } -> do
                    for_ collectedErrors $ \e -> do
                        let shown =
                                if explain
                                    then explainNestedImportErrors e
                                    else e
                        System.IO.hPutStrLn System.IO.stderr (show shown)
                    -- Same span 'SourcedException' prints.  Collecting the
                    -- inner errors dropped it, so the parent file and the
                    -- import text would otherwise be missing.
                    System.IO.hPutStrLn System.IO.stderr ""
                    System.IO.hPutStrLn
                        System.IO.stderr
                        ( Pretty.String.renderString
                            (Dhall.Pretty.layout (Pretty.pretty collectedSrc))
                        )
                when (not explain) $
                    System.IO.hPutStrLn
                        System.IO.stderr
                        "\ESC[2mUse \"dhall --explain\" for detailed errors\ESC[0m"
                exitFailure

    let resolve file cacheMode expression = do
            ((resolved, shared), status) <-
                State.runStateT
                    (Dhall.Import.loadWithShared expression)
                    ( set Dhall.Import.remoteImportMode remoteImportMode
                    $ set Dhall.Import.semanticCacheMode cacheMode
                    $ (toStatus file)
                        { _importErrorMode = CollectErrors
                        , _logFlags = logFlags
                        , _parserImplementation = parserImplementation
                        , _keepVerifiedSource = True
                        }
                    )
            dieOnImportErrors (reverse (_collectedImportErrors status))
            return (resolved, shared, status)

    let getExpression = Dhall.Util.getExpressionWith parserImplementation censor

    -- The characterSet detection used here only works on the source
    -- expression, before any transformation is applied. This helper is there
    -- make sure the detection is done on the correct expr.
    let getExpressionAndCharacterSet file = do
            expr <- getExpression file

            let characterSet = chooseCharsetOrUseDefault (detectCharacterSet expr) chosenCharacterSet

            return (expr, characterSet)

    let handle io =
            Control.Exception.catches io
                [ Handler handleTypeError
                , Handler handleImported
                , Handler handleSourcedMissingImports
                , Handler handleMissingImports
                , Handler handleExitCode
                , Handler handleAll
                ]
          where
            handleAll e = do
                let string = show (e :: SomeException)
                when (not (null string)) $ System.IO.hPutStrLn System.IO.stderr string
                System.Exit.exitFailure

            handleTypeError e = Control.Exception.handle handleAll $ do
                let _ = e :: TypeError Src Void
                System.IO.hPutStrLn System.IO.stderr ""
                if explain
                    then
                        case censor of
                            Censor   -> Control.Exception.throwIO (CensoredDetailed (DetailedTypeError e))
                            NoCensor -> Control.Exception.throwIO (DetailedTypeError e)

                    else do
                        Data.Text.IO.hPutStrLn System.IO.stderr "\ESC[2mUse \"dhall --explain\" for detailed errors\ESC[0m"
                        case censor of
                            Censor   -> Control.Exception.throwIO (Censored e)
                            NoCensor -> Control.Exception.throwIO e

            handleImported (Imported ps e) = Control.Exception.handle handleAll $ do
                let _ = e :: TypeError Src Void
                System.IO.hPutStrLn System.IO.stderr ""
                if explain
                    then Control.Exception.throwIO (Imported ps (DetailedTypeError e))
                    else do
                        Data.Text.IO.hPutStrLn System.IO.stderr "\ESC[2mUse \"dhall --explain\" for detailed errors\ESC[0m"
                        Control.Exception.throwIO (Imported ps e)

            handleMissingImports e@(MissingImports _) =
                Control.Exception.handle handleAll $ do
                    System.IO.hPutStrLn System.IO.stderr ""
                    if explain
                        then
                            Control.Exception.throwIO
                                (explainNestedImportErrors (toException e))
                        else do
                            Data.Text.IO.hPutStrLn System.IO.stderr "\ESC[2mUse \"dhall --explain\" for detailed errors\ESC[0m"
                            Control.Exception.throwIO e

            handleSourcedMissingImports (SourcedException src e@(MissingImports _)) =
                Control.Exception.handle handleAll $ do
                    System.IO.hPutStrLn System.IO.stderr ""
                    if explain
                        then
                            Control.Exception.throwIO
                                (explainNestedImportErrors (toException (SourcedException src e)))
                        else do
                            Data.Text.IO.hPutStrLn System.IO.stderr "\ESC[2mUse \"dhall --explain\" for detailed errors\ESC[0m"
                            Control.Exception.throwIO (SourcedException src e)

            handleExitCode e =
                Control.Exception.throwIO (e :: ExitCode)

    let renderDoc :: Handle -> Doc Ann -> IO ()
        renderDoc h doc = do
            let stream = Dhall.Pretty.layout doc

            supportsANSI <- System.Console.ANSI.hSupportsANSI h
            let ansiStream =
                    if supportsANSI && not plain
                    then fmap annToAnsiStyle stream
                    else Pretty.unAnnotateS stream

            Pretty.renderIO h ansiStream
            Data.Text.IO.hPutStrLn h ""

    let writeDocToFile :: FilePath -> Doc ann -> IO ()
        writeDocToFile file doc = do
            let stream = Dhall.Pretty.layout (doc <> "\n")

            AtomicWrite.LazyText.atomicWriteFile file (Pretty.Text.renderLazy stream)

    -- Quote cutoff, render truncation, and file publication are separate.
    -- A cut quote is incomplete syntax and is never printed as the result.
    -- Truncation may show a UTF-8 prefix on standard output.  A file is
    -- written only when serialization finished completely.
    let publishDoc
            :: Output
            -> Maybe Int
            -> Bool
            -> Doc Ann
            -> String
            -> IO ()
        publishDoc outputTarget maxBytes quoteCut doc exceededMessage = do
            let refuse stdoutText = do
                    case (outputTarget, stdoutText) of
                        (StandardOutput, Just text) ->
                            Data.Text.IO.hPutStrLn System.IO.stdout text
                        _ ->
                            return ()
                    System.IO.hPutStrLn System.IO.stderr exceededMessage
                    Exit.exitFailure

                emitComplete = case outputTarget of
                    StandardOutput ->
                        renderDoc System.IO.stdout doc
                    OutputFile path ->
                        writeDocToFile path doc

            if quoteCut
                then refuse (Just "…")
                else case maxBytes of
                    Nothing ->
                        emitComplete
                    Just nbytes ->
                        case prettyBounded nbytes doc of
                            Truncated text ->
                                refuse (Just text)
                            Complete _ ->
                                emitComplete

    handle $ case mode of
        Version ->
            putStrLn dhallVersionString

        Default {..} -> do
            if version
                then do
                    putStrLn dhallVersionString
                    Exit.exitSuccess
                else return ()

            (expression, characterSet) <- getExpressionAndCharacterSet file

            (resolvedExpression, sharedExpression, status) <-
                resolve file semanticCacheMode expression

            let reportAllocation = do
                    System.IO.hPutStrLn System.IO.stderr
                        "Error: evaluation exceeded --max-allocation"
                    Exit.exitFailure

                reportTime = do
                    System.IO.hPutStrLn System.IO.stderr
                        "Error: evaluation exceeded --max-evaluation-time"
                    Exit.exitFailure

                -- Type-checking, alpha-normalization, CSE, and layout sit
                -- inside the work limits.  Publication happens afterwards so a
                -- timeout cannot leave a prefix in the output file.
                prepare inferredType evaluated quoteCut = do
                    let alphaNormalizedExpression =
                            if alpha
                            then Dhall.Core.alphaNormalize evaluated
                            else evaluated

                        annotatedExpression =
                            if annotate
                            then Annot alphaNormalizedExpression inferredType
                            else alphaNormalizedExpression

                        displayed =
                            Dhall.Core.prettyWithCSE cse annotatedExpression

                        doc =
                            Dhall.Pretty.prettyCharacterSet
                                characterSet
                                displayed

                    -- Force layout under the work limit.  The later publish
                    -- step writes a document that has already been measured.
                    case maxOutputSize of
                        Just nbytes ->
                            case prettyBounded nbytes doc of
                                Truncated text ->
                                    Control.Exception.evaluate (Data.Text.length text) >> return ()
                                Complete text ->
                                    Control.Exception.evaluate (Data.Text.length text) >> return ()
                        Nothing ->
                            Control.Exception.evaluate
                                (Data.Text.length
                                    (Pretty.Text.renderStrict (Dhall.Pretty.layout doc)))
                                >> return ()
                    return (doc, quoteCut)

                publishPrepared (doc, quoteCut) =
                    publishDoc
                        output
                        maxOutputSize
                        quoteCut
                        doc
                        "Error: normal form exceeded --max-output-size"

            let evalShared = do
                    -- With CSE the byte budget applies to the final document,
                    -- after alpha-normalization and any annotation.  Quoting
                    -- stops early only when CSE is off, where that quote is
                    -- the document.
                    let quoteLimit =
                            if isJust cse then Nothing else maxOutputSize
                        (normalForm, quoteCut) =
                            Dhall.Import.normalizeLoadedCapped
                                quoteLimit
                                status
                                sharedExpression
                    forced <- Control.Exception.evaluate (force normalForm)
                    return (forced, quoteCut)

            case maxEvaluationTime of
                Nothing -> do
                    when (Dhall.Import.Types._logTypecheck logFlags) $
                        Dhall.Util.printLog Dhall.Util.LogTypecheck ("Typechecking " <> describeInput file)
                    inferredType <-
                        Dhall.Core.throws
                            =<< State.evalStateT
                                (Dhall.Import.typecheckLoaded
                                    expression
                                    resolvedExpression
                                )
                                status
                    when (Dhall.Import.Types._logNF logFlags) $
                        Dhall.Util.printLog Dhall.Util.LogNF ("Normalizing " <> describeInput file)
                    outcome <- case (maxAllocation, maxOutputSize) of
                        (Nothing, Nothing) ->
                            return
                                ( Right
                                    ( Dhall.Import.normalizeLoaded
                                        status
                                        sharedExpression
                                    , False
                                    )
                                )
                        _ ->
                            runLimited maxAllocation Nothing evalShared
                    case outcome of
                        Left AllocationExceeded -> reportAllocation
                        Left TimeExceeded -> reportTime
                        Right (evaluated, quoteCut) -> do
                            prepared <- prepare inferredType evaluated quoteCut
                            publishPrepared prepared
                Just seconds -> do
                    outcome <-
                        runLimited Nothing (Just (secondsToMicros seconds)) $ do
                            when (Dhall.Import.Types._logTypecheck logFlags) $
                                Dhall.Util.printLog Dhall.Util.LogTypecheck ("Typechecking " <> describeInput file)
                            inferredType <-
                                Dhall.Core.throws
                                    =<< State.evalStateT
                                        (Dhall.Import.typecheckLoaded
                                            expression
                                            resolvedExpression
                                        )
                                        status
                            when (Dhall.Import.Types._logNF logFlags) $
                                Dhall.Util.printLog Dhall.Util.LogNF ("Normalizing " <> describeInput file)
                            (evaluated, quoteCut) <-
                                withAllocationLimit maxAllocation evalShared
                            prepare inferredType evaluated quoteCut
                    case outcome of
                        Left AllocationExceeded -> reportAllocation
                        Left TimeExceeded -> reportTime
                        Right prepared -> publishPrepared prepared

        Resolve { resolveMode = Just Dot, ..} -> do
            expression <- getExpression file

            (Dhall.Import.Types.Status { _graph, _stack, _collectedImportErrors }) <-
                State.execStateT
                    (Dhall.Import.loadWith expression)
                    ( set Dhall.Import.remoteImportMode remoteImportMode
                    $ set Dhall.Import.semanticCacheMode semanticCacheMode
                    $ (toStatus file)
                        { _importErrorMode = CollectErrors
                        , _logFlags = logFlags
                        , _parserImplementation = parserImplementation
                        }
                    )

            dieOnImportErrors (reverse _collectedImportErrors)

            let (rootImport :| _) = _stack
                imports = rootImport : map parent _graph ++ map child _graph
                importIds = Data.Map.fromList (zip imports [0 ..])

            let dotNode (i, nodeId) =
                    dotNodeLine
                        nodeId
                        [ ("label", Data.Text.unpack $ pretty (convert i))
                        , ("shape", "box")
                        , ("style", "rounded")
                        ]
                  where
                    convert = noHeaders . Dhall.Import.chainedImport

            let dotEdge (Depends parent child) =
                    case (Data.Map.lookup parent importIds, Data.Map.lookup child importIds) of
                        (Just from, Just to) -> [dotEdgeLine from to]
                        _                    -> []

            let statements =
                    "rankdir=\"LR\";"
                        :  map dotNode (Data.Map.assocs importIds)
                        ++ concatMap dotEdge _graph

            putStr ("strict " <> showDotGraph statements)

        Resolve { resolveMode = Just ListImmediateDependencies, ..} -> do
            expression <- getExpression file

            mapM_ (print . Pretty.pretty . noHeaders) expression

        Resolve { resolveMode = Just ListTransitiveDependencies, ..} -> do
            expression <- getExpression file

            (Dhall.Import.Types.Status { _cache, _collectedImportErrors }) <-
                State.execStateT
                    (Dhall.Import.loadWith expression)
                    ( set Dhall.Import.remoteImportMode remoteImportMode
                    $ set Dhall.Import.semanticCacheMode semanticCacheMode
                    $ (toStatus file)
                        { _importErrorMode = CollectErrors
                        , _logFlags = logFlags
                        , _parserImplementation = parserImplementation
                        }
                    )

            dieOnImportErrors (reverse _collectedImportErrors)

            mapM_ print
                 .   fmap ( Pretty.pretty
                          . noHeaders
                          . Dhall.Import.chainedImport
                          )
                 .   reverse
                 .   Dhall.Map.keys
                 $   _cache

        Resolve { resolveMode = Nothing, ..} -> do
            -- Unhashed Code imports are not β-normalized; this prints the
            -- import-free typechecked tree, which may still contain lets.
            -- Hashed Code imports stay β-normal here.  Shared evaluation
            -- keeps the resolved source after a verified miss, so this
            -- command uses 'loadWith' rather than the shared loader.
            (expression, characterSet) <- getExpressionAndCharacterSet file

            (resolvedExpression, status) <-
                State.runStateT
                    (Dhall.Import.loadWith expression)
                    ( set Dhall.Import.remoteImportMode remoteImportMode
                    $ set Dhall.Import.semanticCacheMode semanticCacheMode
                    $ (toStatus file)
                        { _importErrorMode = CollectErrors
                        , _logFlags = logFlags
                        , _parserImplementation = parserImplementation
                        }
                    )
            dieOnImportErrors (reverse (_collectedImportErrors status))

            let displayed =
                    Dhall.Core.prettyWithCSE cse resolvedExpression
                doc =
                    Dhall.Pretty.prettyCharacterSet characterSet displayed
                publish =
                    publishDoc
                        StandardOutput
                        maxOutputSize
                        False
                        doc
                        "Error: resolved expression exceeded --max-output-size"
            case maxEvaluationTime of
                Nothing ->
                    publish
                Just seconds -> do
                    outcome <-
                        runLimited
                            Nothing
                            (Just (secondsToMicros seconds))
                            (Control.Exception.evaluate
                                (case prettyBounded (fromMaybe maxBound maxOutputSize) doc of
                                    Complete text -> Data.Text.length text
                                    Truncated text -> Data.Text.length text))
                    case outcome of
                        Left AllocationExceeded -> do
                            System.IO.hPutStrLn System.IO.stderr
                                "Error: evaluation exceeded --max-allocation"
                            Exit.exitFailure
                        Left TimeExceeded -> do
                            System.IO.hPutStrLn System.IO.stderr
                                "Error: evaluation exceeded --max-evaluation-time"
                            Exit.exitFailure
                        Right _ ->
                            publish

        Normalize {..} -> do
            (expression, characterSet) <- getExpressionAndCharacterSet file

            resolvedExpression <- Dhall.Import.assertNoImports expression

            let reportAllocation = do
                    System.IO.hPutStrLn System.IO.stderr
                        "Error: evaluation exceeded --max-allocation"
                    Exit.exitFailure

                reportTime = do
                    System.IO.hPutStrLn System.IO.stderr
                        "Error: evaluation exceeded --max-evaluation-time"
                    Exit.exitFailure

                quoteLimit =
                    if isJust cse then Nothing else maxOutputSize

                work = do
                    when (Dhall.Import.Types._logTypecheck logFlags) $
                        Dhall.Util.printLog Dhall.Util.LogTypecheck ("Typechecking " <> describeInput file)

                    _ <- Dhall.Core.throws (Dhall.TypeCheck.typeOf resolvedExpression)

                    when (Dhall.Import.Types._logNF logFlags) $
                        Dhall.Util.printLog Dhall.Util.LogNF ("Normalizing " <> describeInput file)

                    (normalizedExpression, quoteCut) <-
                        Bounded.normalizeCapped quoteLimit resolvedExpression

                    let alphaNormalizedExpression =
                            if alpha
                            then Dhall.Core.alphaNormalize normalizedExpression
                            else normalizedExpression

                        displayed =
                            Dhall.Core.prettyWithCSE cse alphaNormalizedExpression

                        doc =
                            Dhall.Pretty.prettyCharacterSet
                                characterSet
                                displayed

                    case maxOutputSize of
                        Just nbytes ->
                            case prettyBounded nbytes doc of
                                Truncated text ->
                                    Control.Exception.evaluate (Data.Text.length text) >> return ()
                                Complete text ->
                                    Control.Exception.evaluate (Data.Text.length text) >> return ()
                        Nothing ->
                            return ()
                    return (doc, quoteCut)

            outcome <-
                case (maxAllocation, maxEvaluationTime) of
                    (Nothing, Nothing) ->
                        Right <$> work
                    (allocation, timeout) ->
                        runLimited
                            allocation
                            (fmap secondsToMicros timeout)
                            work
            case outcome of
                Left AllocationExceeded -> reportAllocation
                Left TimeExceeded -> reportTime
                Right (doc, quoteCut) ->
                    publishDoc
                        StandardOutput
                        maxOutputSize
                        quoteCut
                        doc
                        "Error: normal form exceeded --max-output-size"

        Type {..} -> do
            -- Inference sees the resolved (possibly unreduced) tree, so
            -- pretty-printed binder names may differ from a fully
            -- normalized import.
            (expression, characterSet) <- getExpressionAndCharacterSet file

            (resolvedExpression, _, status) <-
                resolve file semanticCacheMode expression

            let reportAllocation = do
                    System.IO.hPutStrLn System.IO.stderr
                        "Error: evaluation exceeded --max-allocation"
                    Exit.exitFailure

                reportTime = do
                    System.IO.hPutStrLn System.IO.stderr
                        "Error: evaluation exceeded --max-evaluation-time"
                    Exit.exitFailure

                inferType = case (maxOutputSize, cse) of
                    (Just nbytes, Nothing) -> do
                        when (Dhall.Import.Types._logTypecheck logFlags) $
                            Dhall.Util.printLog Dhall.Util.LogTypecheck ("Typechecking " <> describeInput file)
                        Dhall.Core.throws
                            =<< State.evalStateT
                                (Dhall.Import.typecheckLoadedBounded
                                    (Just nbytes)
                                    expression
                                    resolvedExpression
                                )
                                status
                    _ -> do
                        when (Dhall.Import.Types._logTypecheck logFlags) $
                            Dhall.Util.printLog Dhall.Util.LogTypecheck ("Typechecking " <> describeInput file)
                        inferredType <-
                            Dhall.Core.throws
                                =<< State.evalStateT
                                    (Dhall.Import.typecheckLoaded
                                        expression
                                        resolvedExpression
                                    )
                                    status
                        return (inferredType, False)

                prepareType (inferredType, quoteCut) = do
                    let displayed =
                            Dhall.Core.prettyWithCSE cse inferredType
                        doc =
                            Dhall.Pretty.prettyCharacterSet
                                characterSet
                                displayed
                    case maxOutputSize of
                        Just nbytes ->
                            case prettyBounded nbytes doc of
                                Truncated text ->
                                    Control.Exception.evaluate (Data.Text.length text) >> return ()
                                Complete text ->
                                    Control.Exception.evaluate (Data.Text.length text) >> return ()
                        Nothing ->
                            return ()
                    return (doc, quoteCut)

                produce = do
                    inferred <- inferType
                    if quiet
                        then return Nothing
                        else Just <$> prepareType inferred

            let publishPreparedType Nothing =
                    return ()
                publishPreparedType (Just (doc, quoteCut)) =
                    publishDoc
                        StandardOutput
                        maxOutputSize
                        quoteCut
                        doc
                        "Error: type exceeded --max-output-size"

            case maxEvaluationTime of
                Nothing ->
                    case maxAllocation of
                        Nothing ->
                            produce >>= publishPreparedType
                        Just _ -> do
                            outcome <-
                                runLimited maxAllocation Nothing produce
                            case outcome of
                                Left AllocationExceeded -> reportAllocation
                                Left TimeExceeded -> reportTime
                                Right prepared -> publishPreparedType prepared
                Just seconds -> do
                    outcome <-
                        runLimited maxAllocation (Just (secondsToMicros seconds)) produce
                    case outcome of
                        Left AllocationExceeded -> reportAllocation
                        Left TimeExceeded -> reportTime
                        Right prepared -> publishPreparedType prepared

        Repl ->
            Dhall.Repl.replWithLogFlags
                (chooseCharsetOrUseDefault Unicode chosenCharacterSet) -- Default to Unicode if no characterSet specified
                explain
                Dhall.Repl.ReplLimits
                    { replMaxOutputSize = maxOutputSize
                    , replMaxAllocation = maxAllocation
                    , replMaxEvaluationTime = maxEvaluationTime
                    , replCSE = cse
                    }
                remoteImportMode
                logFlags
                parserImplementation

        -- Each side is rendered as its own diff skeleton.  CSE would rename
        -- shared pieces independently and report changes that are not in the
        -- expressions, so this command ignores @--cse@.
        Diff {..} -> do
            let diffSettings =
                      set Dhall.logFlags logFlags
                    . set Dhall.remoteImportMode remoteImportMode
                    . set Dhall.parserImplementation parserImplementation
                    $ Dhall.defaultInputSettings

            expression1 <- Dhall.inputExprWithSettings diffSettings expr1

            expression2 <- Dhall.inputExprWithSettings diffSettings expr2

            let diff = Dhall.Diff.diffNormalized expression1 expression2

            renderDoc System.IO.stdout (Dhall.Diff.doc diff)

            if Dhall.Diff.same diff
                then return ()
                else Exit.exitFailure

        Format {..} -> do
            when deprecatedInPlace $
                System.IO.hPutStrLn System.IO.stderr "Warning: the flag \"--inplace\" is deprecated"

            Dhall.Format.format Dhall.Format.Format{..}

        Freeze {..} -> do
            when deprecatedInPlace $
                System.IO.hPutStrLn System.IO.stderr "Warning: the flag \"--inplace\" is deprecated"

            let scope = if all_ then AllImports else OnlyRemoteImports

            let intent = if cache then Cache else Secure

            let freezeSettings =
                      set Dhall.logFlags logFlags
                    . set Dhall.remoteImportMode remoteImportMode
                    . set Dhall.parserImplementation parserImplementation
                    $ Dhall.defaultEvaluateSettings

            Dhall.Freeze.freezeWithSettings
                freezeSettings
                outputMode
                transitivity
                inputs
                scope
                intent
                chosenCharacterSet
                censor

        Hash {..} -> do
            expression <- getExpression file

            (resolvedExpression, sharedExpression, status) <-
                resolve file UseSemanticCache expression

            normalizedExpression <-
                case Dhall.Import.singleCodeImport expression of
                    Just import_ -> do
                        maybeSemantics <-
                            Dhall.Import.lookupCachedImportSemantics status import_
                        case maybeSemantics of
                            Just importSemantics ->
                                Dhall.Import.alphaBetaNormalForIntegrityHash
                                    status
                                    Nothing
                                    import_
                                    importSemantics
                            Nothing -> do
                                when (Dhall.Import.Types._logTypecheck logFlags) $
                                    Dhall.Util.printLog Dhall.Util.LogTypecheck ("Typechecking " <> describeInput file)
                                _ <-
                                    Dhall.Core.throws
                                        =<< State.evalStateT
                                            (Dhall.Import.typecheckLoaded
                                                expression
                                                resolvedExpression
                                            )
                                            status
                                when (Dhall.Import.Types._logNF logFlags) $
                                    Dhall.Util.printLog Dhall.Util.LogNF ("Normalizing " <> describeInput file)
                                return
                                    ( Dhall.Core.alphaNormalize
                                        ( Dhall.Import.normalizeLoaded
                                            status
                                            sharedExpression
                                        )
                                    )
                    Nothing -> do
                        when (Dhall.Import.Types._logTypecheck logFlags) $
                            Dhall.Util.printLog Dhall.Util.LogTypecheck ("Typechecking " <> describeInput file)
                        _ <-
                            Dhall.Core.throws
                                =<< State.evalStateT
                                    (Dhall.Import.typecheckLoaded
                                        expression
                                        resolvedExpression
                                    )
                                    status
                        when (Dhall.Import.Types._logNF logFlags) $
                            Dhall.Util.printLog Dhall.Util.LogNF ("Normalizing " <> describeInput file)
                        return
                            ( Dhall.Core.alphaNormalize
                                ( Dhall.Import.normalizeLoaded
                                    status
                                    sharedExpression
                                )
                            )

            if cache
                then Dhall.Import.writeExpressionToSemanticCache normalizedExpression
                else return ()

            Data.Text.IO.putStrLn (Dhall.Import.hashExpressionToCode normalizedExpression)

        Lint { transitivity = transitivity0, ..} -> do
            when deprecatedInPlace $
                System.IO.hPutStrLn System.IO.stderr "Warning: the flag \"--inplace\" is deprecated"

            handleMultipleChecksFailed "lint" "linted" go inputs
          where
            go input = do
                let directory = case input of
                        StandardInput  -> "."
                        InputFile file -> System.FilePath.takeDirectory file

                let status = Dhall.Import.emptyStatus directory

                (inputName, originalText, transitivity) <- case input of
                    InputFile file -> do
                        text <- Data.Text.IO.readFile file

                        return (file, text, transitivity0)
                    StandardInput -> do
                        text <- Data.Text.IO.getContents

                        return ("(input)", text, NonTransitive)

                (Header header, parsedExpression) <-
                    Dhall.Util.getExpressionAndHeaderFromStdinTextWith parserImplementation censor inputName originalText

                let characterSet = chooseCharsetOrUseDefault (detectCharacterSet parsedExpression) chosenCharacterSet

                case transitivity of
                    Transitive ->
                        for_ parsedExpression $ \import_ -> do
                            maybeFilepath <- Dhall.Import.dependencyToFile status import_

                            for_ maybeFilepath $ \filepath ->
                                go (InputFile filepath)

                    NonTransitive ->
                        return ()

                let lintedExpression = Dhall.Lint.lint parsedExpression

                let doc =   Pretty.pretty header
                        <>  Dhall.Pretty.prettyCharacterSet characterSet lintedExpression

                let stream = Dhall.Pretty.layout doc

                let modifiedText = Pretty.Text.renderStrict stream <> "\n"

                case outputMode of
                    Write -> do
                        case input of
                            InputFile file ->
                                if originalText == modifiedText
                                    then return ()
                                    else writeDocToFile file doc

                            StandardInput ->
                                renderDoc System.IO.stdout doc

                        return (Right ())

                    Check ->
                        return $
                            if originalText == modifiedText
                                then Right ()
                                else Left CheckFailed{..}

        Encode {..} -> do
            expression <- getExpression file

            let bytes = Dhall.Binary.encodeExpression (Dhall.Core.denote expression)

            if json
                then do
                    let decoder = Codec.CBOR.JSON.decodeValue False

                    (_, value) <- Dhall.Core.throws (Codec.CBOR.Read.deserialiseFromBytes decoder bytes)

                    let jsonBytes = Data.Aeson.Encode.Pretty.encodePretty value

                    Data.ByteString.Lazy.Char8.putStrLn jsonBytes

                else
                    Data.ByteString.Lazy.putStr bytes

        Decode {..} -> do
            bytes <-
                case file of
                    InputFile f   -> Data.ByteString.Lazy.readFile f
                    StandardInput -> Data.ByteString.Lazy.getContents

            expression <-
                if json
                    then do
                        value <- case Data.Aeson.eitherDecode' bytes of
                            Left  string -> fail string
                            Right value  -> return value

                        let encoding = Codec.CBOR.JSON.encodeValue value

                        let cborgBytes = Codec.CBOR.Write.toLazyByteString encoding

                        Dhall.Core.throws (Dhall.Binary.decodeExpression cborgBytes)
                    else
                        Dhall.Core.throws (Dhall.Binary.decodeExpression bytes)


            if quiet
                then return ()
                else do
                    let decoded =
                            Dhall.Core.prettyWithCSE
                                cse
                                (Dhall.Core.renote expression :: Expr Src Import)
                        doc =
                            Dhall.Pretty.prettyCharacterSet
                                (chooseCharsetOrUseDefault Unicode chosenCharacterSet) -- default to Unicode
                                decoded
                        publish =
                            publishDoc
                                StandardOutput
                                maxOutputSize
                                False
                                doc
                                "Error: decoded expression exceeded --max-output-size"
                    case maxEvaluationTime of
                        Nothing ->
                            publish
                        Just seconds -> do
                            outcome <-
                                runLimited
                                    Nothing
                                    (Just (secondsToMicros seconds))
                                    (Control.Exception.evaluate
                                        (case prettyBounded (fromMaybe maxBound maxOutputSize) doc of
                                            Complete text -> Data.Text.length text
                                            Truncated text -> Data.Text.length text))
                            case outcome of
                                Left AllocationExceeded -> do
                                    System.IO.hPutStrLn System.IO.stderr
                                        "Error: evaluation exceeded --max-allocation"
                                    Exit.exitFailure
                                Left TimeExceeded -> do
                                    System.IO.hPutStrLn System.IO.stderr
                                        "Error: evaluation exceeded --max-evaluation-time"
                                    Exit.exitFailure
                                Right _ ->
                                    publish

        Text {..} -> do
            expression <- getExpression file

            (resolvedExpression, sharedExpression, status) <-
                resolve file UseSemanticCache expression

            when (Dhall.Import.Types._logTypecheck logFlags) $
                Dhall.Util.printLog Dhall.Util.LogTypecheck ("Typechecking " <> describeInput file)

            _ <-
                Dhall.Core.throws
                    =<< State.evalStateT
                        (Dhall.Import.typecheckLoaded
                            (Annot expression (Dhall.Core.Text :: Expr Src Import))
                            (Annot resolvedExpression Dhall.Core.Text)
                        )
                        status

            when (Dhall.Import.Types._logNF logFlags) $
                Dhall.Util.printLog Dhall.Util.LogNF ("Normalizing " <> describeInput file)

            let normalizedExpression =
                    Dhall.Import.normalizeLoaded status sharedExpression

            case normalizedExpression of
                Dhall.Core.TextLit (Dhall.Core.Chunks [] text) ->
                    let write = case output of
                          StandardOutput -> Data.Text.IO.putStr
                          OutputFile file_ -> Data.Text.IO.writeFile file_
                    in write text
                _ -> do
                    let invalidDecoderExpected :: Expr Void Void
                        invalidDecoderExpected = Dhall.Core.Text

                    let invalidDecoderExpression :: Expr Void Void
                        invalidDecoderExpression = normalizedExpression

                    Control.Exception.throwIO (Dhall.InvalidDecoder {..})

        Tags {..} -> do
            tags <- Dhall.Tags.generateWith parserImplementation input suffixes followSymlinks

            case output of
                OutputFile file ->
                    System.IO.withFile file System.IO.WriteMode (`Data.Text.IO.hPutStr` tags)

                StandardOutput -> Data.Text.IO.putStrLn tags

        DirectoryTree {..} -> do
            expression <- getExpression file

            (resolvedExpression, sharedExpression, status) <-
                resolve file UseSemanticCache expression

            when (Dhall.Import.Types._logTypecheck logFlags) $
                Dhall.Util.printLog Dhall.Util.LogTypecheck ("Typechecking " <> describeInput file)

            _ <-
                Dhall.Core.throws
                    =<< State.evalStateT
                        (Dhall.Import.typecheckLoaded expression resolvedExpression)
                        status

            when (Dhall.Import.Types._logNF logFlags) $
                Dhall.Util.printLog Dhall.Util.LogNF ("Normalizing " <> describeInput file)

            let normalizedExpression =
                    Dhall.Import.normalizeLoaded status sharedExpression

            DirectoryTree.toDirectoryTree directoryTreeOptions path normalizedExpression

        Dhall.Main.Schemas{..} ->
            Dhall.Schemas.schemasCommand Dhall.Schemas.Schemas
                { input = file
                , logFlags = logFlags
                , ..
                }

        SyntaxTree {..} -> do
            expression <- getExpression file

            if noted then
                Text.Pretty.Simple.pPrintNoColor expression
            else
                let denoted :: Expr Void Import
                    denoted = Dhall.Core.denote expression
                in Text.Pretty.Simple.pPrintNoColor denoted

        Package {..} -> do
            let options = appEndo
                    (maybe mempty (Endo . set Dhall.Package.characterSet) chosenCharacterSetAsMaybe
                    <> packageOptions
                    ) Dhall.Package.defaultOptions
            writePackage options packageFiles
              where
                chosenCharacterSetAsMaybe :: Maybe CharacterSet
                chosenCharacterSetAsMaybe = case chosenCharacterSet of
                    AutoInferCharSet -> Nothing
                    Specify c -> Just c  


-- | Entry point for the @dhall@ executable
main :: IO ()
main = do
    options <- Options.Applicative.execParser parserInfoOptions

    Dhall.Main.command options

-- Render a Graphviz digraph in the form dotgen's showDot produced:
--
-- > digraph G {
-- > rankdir="LR";
-- > u0[label="...",shape="box",style="rounded"];
-- > u0 -> u1;
-- >
-- > }
--
-- Node ids are the non-negative ids userNodeId printed (u0, u1, ...).
-- The caller prefixes "strict ".
showDotGraph :: [String] -> String
showDotGraph statements = "digraph G {\n" ++ unlines statements ++ "\n}\n"

dotNodeLine :: Int -> [(String, String)] -> String
dotNodeLine nodeId attrs = "u" ++ show nodeId ++ dotAttrs attrs ++ ";"

dotEdgeLine :: Int -> Int -> String
dotEdgeLine from to = "u" ++ show from ++ " -> " ++ "u" ++ show to ++ ";"

dotAttrs :: [(String, String)] -> String
dotAttrs [] = ""
dotAttrs (attr : rest) =
    "[" ++ dotAttr attr ++ concatMap (\next -> ',' : dotAttr next) rest ++ "]"

dotAttr :: (String, String) -> String
dotAttr (name, value) = name ++ "=\"" ++ foldr showsDotChar "" value ++ "\""

showsDotChar :: Char -> ShowS
showsDotChar '"' = ("\\\"" ++)
showsDotChar '\\' = ("\\\\" ++)
showsDotChar c
    | isPrint c = showChar c
    | otherwise = showLitChar c
