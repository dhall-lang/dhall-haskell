{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE CPP                 #-}
{-# LANGUAGE DeriveAnyClass      #-}
{-# LANGUAGE DeriveDataTypeable  #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications    #-}

{-# OPTIONS_GHC -Wall #-}

{-| Dhall lets you import external expressions located either in local files or
    hosted on network endpoints.

    To import a local file as an expression, just insert the path to the file,
    prepending a @./@ if the path is relative to the current directory.  For
    example, if you create a file named @id@ with the following contents:

    > $ cat id
    > λ(a : Type) → λ(x : a) → x

    Then you can use the file directly within a @dhall@ program just by
    referencing the file's path:

    > $ dhall
    > ./id Bool True
    > <Ctrl-D>
    > Bool
    >
    > True

    Imported expressions may contain imports of their own, too, which will
    continue to be resolved.  However, Dhall will prevent cyclic imports.  For
    example, if you had these two files:

    > $ cat foo
    > ./bar

    > $ cat bar
    > ./foo

    ... Dhall would throw the following exception if you tried to import @foo@:

    > $ dhall
    > ./foo
    > ^D
    > ↳ ./foo
    >   ↳ ./bar
    >
    > Cyclic import: ./foo

    You can also import expressions hosted on network endpoints.  Just use the
    URL

    > http://host[:port]/path

    The compiler expects the downloaded expressions to be in the same format
    as local files, specifically UTF8-encoded source code text.

    For example, if our @id@ expression were hosted at @http://example.com/id@,
    then we would embed the expression within our code using:

    > http://example.com/id

    You can also import expressions stored within environment variables using
    @env:NAME@, where @NAME@ is the name of the environment variable.  For
    example:

    > $ export FOO=1
    > $ export BAR='"Hi"'
    > $ export BAZ='λ(x : Bool) → x == False'
    > $ dhall <<< "{ foo = env:FOO , bar = env:BAR , baz = env:BAZ }"
    > { bar : Text, baz : ∀(x : Bool) → Bool, foo : Integer }
    >
    > { bar = "Hi", baz = λ(x : Bool) → x == False, foo = 1 }

    If you wish to import the raw contents of an impoert as @Text@ then add
    @as Text@ to the end of the import:

    > $ dhall <<< "http://example.com as Text"
    > Text
    >
    > "<!doctype html>\n<html>\n<head>\n    <title>Example Domain</title>\n\n    <meta
    >  charset=\"utf-8\" />\n    <meta http-equiv=\"Content-type\" content=\"text/html
    > ; charset=utf-8\" />\n    <meta name=\"viewport\" content=\"width=device-width,
    > initial-scale=1\" />\n    <style type=\"text/css\">\n    body {\n        backgro
    > und-color: #f0f0f2;\n        margin: 0;\n        padding: 0;\n        font-famil
    > y: \"Open Sans\", \"Helvetica Neue\", Helvetica, Arial, sans-serif;\n        \n
    >    }\n    div {\n        width: 600px;\n        margin: 5em auto;\n        paddi
    > ng: 50px;\n        background-color: #fff;\n        border-radius: 1em;\n    }\n
    >     a:link, a:visited {\n        color: #38488f;\n        text-decoration: none;
    > \n    }\n    @media (max-width: 700px) {\n        body {\n            background
    > -color: #fff;\n        }\n        div {\n            width: auto;\n            m
    > argin: 0 auto;\n            border-radius: 0;\n            padding: 1em;\n
    >   }\n    }\n    </style>    \n</head>\n\n<body>\n<div>\n    <h1>Example Domain</
    > h1>\n    <p>This domain is established to be used for illustrative examples in d
    > ocuments. You may use this\n    domain in examples without prior coordination or
    >  asking for permission.</p>\n    <p><a href=\"http://www.iana.org/domains/exampl
    > e\">More information...</a></p>\n</div>\n</body>\n</html>\n"
-}

module Dhall.Import (
    -- * Import
      load
    , loadWithManager
    , loadRelativeTo
    , loadWithStatus
    , loadWith
    , loadWithHoles
    , loadWithShared
    , loadCollectingShared
    , normalizeLoaded
    , normalizeLoadedCapped
    , localToPath
    , hashExpression
    , hashExpressionToCode
    , writeExpressionToSemanticCache
    , assertNoImports
    , Manager
    , defaultNewManager
    , CacheWarning(..)
    , Status(..)
    , ImportRef (..)
    , ImportHole (..)
    , SemanticCacheMode(..)
    , RemoteImportMode(..)
    , remoteImportMode
    , Chained (..)
    , chainedFromLocalHere
    , chainedChangeMode
    , emptyStatus
    , emptyStatusWithManager
    , envOriginHeaders
    , makeEmptyStatus
    , remoteStatus
    , remoteStatusWithManager
    , fetchRemote
    , stack
    , cache
    , importTypes
    , Depends(..)
    , graph
    , remote
    , remoteBytes
    , toHeaders
    , substitutions
    , resolvedSubstitutions
    , merkleHashCache
    , normalizer
    , startingContext
    , typecheckWithAlreadyCheckedImports
    , typecheckWithAlreadyCheckedImportsBounded
    , typecheckParsedInContext
    , typecheckLoaded
    , typecheckLoadedBounded
    , loadRelativeToAndTypecheck
    , loadRelativeToTypecheckAndNormalize
    , loadRelativeToTypecheckAndNormalizeWith
    , reportWarning
    , LogFlags(..)
    , defaultLogFlags
    , LogPhase(..)
    , logFlags
    , ParserImplementation(..)
    , parserImplementation
    , reportLog
    , chainImport
    , dependencyToFile
    , ImportSemantics
    , NormalizationStatus (..)
    , importSemantics
    , importNormalizationStatus
    , importEdgeHash
    , alphaBetaNormalForIntegrityHash
    , singleCodeImport
    , prettyImport
    , lookupCachedImportSemantics
    , HTTPHeader
    , Cycle(..)
    , ReferentiallyOpaque(..)
    , Imported(..)
    , ImportResolutionDisabled(..)
    , PrettyHttpException(..)
    , RemoteImportsDisabled(..)
    , MissingFile(..)
    , MissingEnvironmentVariable(..)
    , MissingImports(..)
    , HashMismatch(..)
    , ImportErrorMode(..)
    , KnownImportType(..)
    , CollectedImportError(..)
    , ResolvedImportSource(..)
    , importErrorMode
    , verifySemanticHash
    , collectedImportErrors
    , importSources
    , plainShowImportError
    , loadCollecting
    , decodeSemanticCache
    ) where

import Control.Applicative        (Alternative (..))
import Control.Exception
    ( Exception
    , IOException
    , SomeException
    , toException
    )
import Control.Monad              (foldM, when)
import Control.Monad.Trans.Class  (lift)
import Control.Monad.Catch        (MonadCatch (catch), finally, handle, throwM)
import Control.Monad.IO.Class     (MonadIO (..))
import Control.Monad.State.Strict (MonadState, StateT)
import Data.ByteString            (ByteString)
import Data.IORef                 (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List.NonEmpty         (NonEmpty (..), nonEmpty)
import Data.Maybe                 (fromMaybe)
import Data.Text                  (Text)
import Data.Typeable              (Typeable)
import Data.Void                  (Void, absurd)
import Dhall.TypeCheck            (TypeError)

import Dhall.Syntax
    ( Chunks (..)
    , Directory (..)
    , Expr (..)
    , File (..)
    , FilePrefix (..)
    , Import (..)
    , ImportHashed (..)
    , ImportMode (..)
    , ImportType (..)
    , URL (..)
    )

import Unsafe.Coerce (unsafeCoerce)
import System.FilePath ((</>))
import System.IO (stderr)
import Text.Megaparsec
    ( SourcePos (SourcePos, sourceName, sourceLine, sourceColumn)
    , mkPos
    )

#ifdef WITH_HTTP
import Dhall.Import.HTTP
#endif
import Dhall.Import.Headers
    ( normalizeHeaders
    , originHeadersTypeExpr
    , toHeaders
    , toOriginHeaders
    )
import Dhall.Import.Types

import Dhall.Parser
    ( ParseError (..)
    , ParserImplementation (..)
    , SourcedException (..)
    , Src (..)
    , exprFromTextWith
    )
import Dhall.Util        (LogPhase (..))
import Lens.Micro        (Lens', set, toListOf)
import Lens.Micro.Extras (view)

import qualified Codec.CBOR.Write                            as Write
import qualified Codec.Serialise
import qualified Control.Exception                           as Exception
import qualified Control.Monad.State.Strict                  as State
import qualified Control.Monad.Trans.Maybe                   as Maybe
import qualified Data.ByteString
import qualified Data.ByteString.Lazy
import qualified Data.IntMap.Lazy                            as LazyIntMap
import qualified Data.List.NonEmpty                          as NonEmpty
import qualified Data.Map                                     as Map
import qualified Data.Maybe                                  as Maybe
import qualified Data.Text                                   as Text
import qualified Data.Text.Encoding                          as Encoding
import qualified Data.Text.IO
import qualified Dhall.Binary
import qualified Dhall.Context
import qualified Dhall.Core                                  as Core
import qualified Dhall.Crypto
import qualified Dhall.Eval                                  as Eval
import qualified Dhall.Map
import qualified Dhall.Pretty.Internal
import qualified Dhall.Substitution
import qualified Dhall.Syntax                                as Syntax
import qualified Dhall.TypeCheck
import qualified System.AtomicWrite.Writer.ByteString.Binary as AtomicWrite.Binary
import qualified System.Directory                            as Directory
import qualified System.Environment
import qualified System.FilePath                             as FilePath
import qualified System.Info

{- $setup

    >>> import Dhall.Syntax
-}

-- | An import failed because of a cycle in the import graph
newtype Cycle = Cycle
    { cyclicImport :: Import  -- ^ The offending cyclic import
    }
  deriving (Typeable)

instance Exception Cycle

instance Show Cycle where
    show (Cycle import_) =
        "\nCyclic import: " ++ Dhall.Pretty.Internal.prettyToString import_

{-| Dhall tries to ensure that all expressions hosted on network endpoints are
    weakly referentially transparent, meaning roughly that any two clients will
    compile the exact same result given the same URL.

    To be precise, a strong interpretaton of referential transparency means that
    if you compiled a URL you could replace the expression hosted at that URL
    with the compiled result.  Let's call this \"static linking\".  Dhall (very
    intentionally) does not satisfy this stronger interpretation of referential
    transparency since \"statically linking\" an expression (i.e. permanently
    resolving all imports) means that the expression will no longer update if
    its dependencies change.

    In general, either interpretation of referential transparency is not
    enforceable in a networked context since one can easily violate referential
    transparency with a custom DNS, but Dhall can still try to guard against
    common unintentional violations.  To do this, Dhall enforces that a
    non-local import may not reference a local import.

    Local imports are defined as:

    * A file

    * A URL with a host of @localhost@ or @127.0.0.1@

    All other imports are defined to be non-local
-}
newtype ReferentiallyOpaque = ReferentiallyOpaque
    { opaqueImport :: Import  -- ^ The offending opaque import
    } deriving (Typeable)

instance Exception ReferentiallyOpaque

instance Show ReferentiallyOpaque where
    show (ReferentiallyOpaque import_) =
        "\nLocal imports are not permitted from remote imports: " ++ Dhall.Pretty.Internal.prettyToString import_

-- | Extend another exception with the current import stack
data Imported e = Imported
    { importStack :: NonEmpty Chained  -- ^ Imports resolved so far, in reverse order
    , nested      :: e                 -- ^ The nested exception
    } deriving (Typeable)

instance Exception e => Exception (Imported e)

instance Show e => Show (Imported e) where
    show (Imported canonicalizedImports e) =
           concat (zipWith indent [0..] toDisplay)
        ++ "\n"
        ++ show e
      where
        indent n import_ =
            "\n" ++ replicate (2 * n) ' ' ++ "↳ " ++ Dhall.Pretty.Internal.prettyToString import_

        canonical = NonEmpty.toList canonicalizedImports

        -- Tthe final (outermost) import is fake to establish the base
        -- directory. Also, we need outermost-first.
        toDisplay = drop 1 (reverse canonical)

-- | Exception thrown when an imported file is missing
newtype MissingFile = MissingFile FilePath
    deriving (Typeable)

instance Exception MissingFile

instance Show MissingFile where
    show (MissingFile path) =
            "\n"
        <>  "\ESC[1;31mError\ESC[0m: Missing file "
        <>  path

-- | Exception thrown when an environment variable is missing
newtype MissingEnvironmentVariable = MissingEnvironmentVariable { name :: Text }
    deriving (Typeable)

instance Exception MissingEnvironmentVariable

instance Show MissingEnvironmentVariable where
    show MissingEnvironmentVariable{..} =
            "\n"
        <>  "\ESC[1;31mError\ESC[0m: Missing environment variable\n"
        <>  "\n"
        <>  "↳ " <> Text.unpack name

-- | List of Exceptions we encounter while resolving Import Alternatives
newtype MissingImports = MissingImports [SomeException]

instance Exception MissingImports

instance Show MissingImports where
    show (MissingImports []) =
            "\n"
        <>  "\ESC[1;31mError\ESC[0m: No valid imports"
    show (MissingImports [e]) = show e
    show (MissingImports es) =
            "\n"
        <>  "\ESC[1;31mError\ESC[0m: Failed to resolve imports. Error list:"
        <>  "\n"
        <>  concatMap (\e -> "\n" <> show e <> "\n") es

throwMissingImport :: (MonadCatch m, Exception e) => e -> m a
throwMissingImport e = throwM (MissingImports [toException e])

-- | A nested file contained import errors already recorded on 'Status'.
--
--   The enclosing import is not type-checked or cached.  The caller replaces
--   it with a placeholder and does not record a second message.
data EnclosingImportFailed = EnclosingImportFailed
    deriving (Show, Typeable)

instance Exception EnclosingImportFailed

-- | Render an import error without ANSI colour codes.
--
--   The 'Show' instances used by the CLI embed colour.  This is the same
--   text with those codes removed, for diagnostics and other plain output.
plainShowImportError :: SomeException -> String
plainShowImportError e = stripAnsi (show e)

stripAnsi :: String -> String
stripAnsi [] = []
stripAnsi ('\ESC' : rest) = stripAnsi (drop 1 (dropWhile (/= 'm') rest))
stripAnsi (c : rest) = c : stripAnsi rest

recordFetched :: Text -> Text -> StateT Status IO ()
recordFetched location text = do
    Status { _stack, _keepImportSources } <- State.get
    let here = NonEmpty.head _stack
        source = ResolvedImportSource (Just text) location
    when _keepImportSources
        (zoom importSources (State.modify' (Dhall.Map.insert here source)))

substitutePlaceholder
    :: Src
    -> Expr Src Import
    -> [SomeException]
    -> StateT Status IO (Expr Src ImportHole)
substitutePlaceholder src inner es = do
    Status { _stack } <- State.get
    let imp = case Core.shallowDenote inner of
            Embed i -> Just i
            _       -> Nothing
        known = case imp of
            Just Import{ importMode = RawText }   -> Just KnownText
            Just Import{ importMode = RawBytes }  -> Just KnownBytes
            Just Import{ importMode = Location }  -> Just KnownLocation
            _                                     -> Nothing
    hole <- nextPlaceholder
    noteEmbeddedHole
    State.modify' $ \s ->
        s { _collectedImportErrors =
                CollectedImportError
                    { collectedSrc = src
                    , collectedImport = imp
                    , collectedStack = _stack
                    , collectedErrors = es
                    , collectedKnownType = known
                    , collectedHole = hole
                    }
                    : _collectedImportErrors s
          }
    return (Embed hole)

nextPlaceholder :: StateT Status IO ImportHole
nextPlaceholder = do
    Status { _placeholderCount } <- State.get
    State.modify' $ \s -> s { _placeholderCount = _placeholderCount + 1 }
    return (ImportHole _placeholderCount)

-- | Count a hole placed into a resolved expression.
--
--   Callers compare the count around one file so they can see a hole without
--   walking that file's inlined tree.
noteEmbeddedHole :: StateT Status IO ()
noteEmbeddedHole =
    State.modify' (\s -> s { _embeddedHoleCount = _embeddedHoleCount s + 1 })

-- | 'True' when the expression contains a hole from a failed import.
--
--   A file that inlines one, including from the in-memory cache, must not be
--   type-checked.
exprHasHole :: Expr s ImportHole -> Bool
exprHasHole expr =
    case Core.shallowDenote expr of
        Embed _ ->
            True
        other ->
            any exprHasHole (toListOf Syntax.subExpressions other)

-- | A loaded import is either a value or a hole standing in for a failure.
data LoadResult = LoadOk ImportSemantics | LoadHole ImportHole

-- | Successful imports are import-free, so the parameter is phantom.
asInlined :: Expr s Void -> Expr s ImportHole
asInlined = unsafeCoerce

-- | Inverse of 'asInlined'.  Valid only when the expression has no 'Embed'.
holeFree :: Expr s ImportHole -> Expr s Void
holeFree = unsafeCoerce

-- | Like 'Core.denote' without rebuilding.  Valid only when the expression has
--   no 'Note'.
noteFree :: Expr s a -> Expr t a
noteFree = unsafeCoerce

-- | Twin used where a hole makes the shared tree unreachable.
--
--   Evaluation runs only after every collected import error has been rejected.
unusedTwin :: Expr s ImportRef
unusedTwin = unsafeCoerce (Core.Const Core.Sort :: Expr s Void)

-- | Decode a semantic-cache entry by its integrity hash.
--
--   The result is the alpha-beta-normal form stored in the cache.  'Nothing'
--   means the entry is absent or cannot be decoded.  This does not fetch.
decodeSemanticCache
    :: Dhall.Crypto.SHA256Digest -> IO (Maybe (Expr Void Void))
decodeSemanticCache hash = do
    mbytes <-
        State.evalStateT
            (fetchFromSemanticCache (\_ -> pure ()) hash)
            CacheWarned
    return $ case mbytes of
        Nothing ->
            Nothing
        Just bytes ->
            case Dhall.Binary.decodeExpression
                    (Data.ByteString.Lazy.fromStrict bytes) of
                Left _ -> Nothing
                Right expr -> Just expr

-- | Resolve imports relative to a directory, collecting every import error.
--
--   'loadRelativeTo' stays fail-fast.  This is what the @dhall@ executable
--   uses.  A non-empty error list means the expression contains 'ImportHole's
--   and must not be treated as a successful result.
loadCollecting
    :: FilePath
    -> SemanticCacheMode
    -> Expr Src Import
    -> IO (Expr Src ImportHole, [CollectedImportError])
loadCollecting rootDirectory semanticCacheMode expression = do
    (expr, status) <-
        State.runStateT
            (loadWithHoles expression)
            (emptyStatus rootDirectory)
                { _semanticCacheMode = semanticCacheMode
                , _importErrorMode = CollectErrors
                }
    return (expr, reverse (_collectedImportErrors status))

-- | Exception thrown when a HTTP url is imported but dhall was built without
-- the @with-http@ Cabal flag.
data CannotImportHTTPURL =
    CannotImportHTTPURL
        String
        (Maybe [HTTPHeader])
    deriving (Typeable)

instance Exception CannotImportHTTPURL

instance Show CannotImportHTTPURL where
    show (CannotImportHTTPURL url _mheaders) =
            "\n"
        <>  "\ESC[1;31mError\ESC[0m: Cannot import HTTP URL.\n"
        <>  "\n"
        <>  "Dhall was compiled without the 'with-http' flag.\n"
        <>  "\n"
        <>  "The requested URL was: "
        <>  url
        <>  "\n"

-- | Exception thrown when a URL import would fetch and remote imports are disabled.
data RemoteImportsDisabled = RemoteImportsDisabled String
    deriving (Typeable)

instance Exception RemoteImportsDisabled

instance Show RemoteImportsDisabled where
    show (RemoteImportsDisabled url) =
            "\n"
        <>  "\ESC[1;31mError\ESC[0m: Remote imports are disabled.\n"
        <>  "\n"
        <>  "The requested URL was: "
        <>  url
        <>  "\n"
        <>  "\n"
        <>  "This import was rejected by --no-remote.\n"
        <>  "Hashed URL imports are rejected too, including semantic-cache hits.\n"
        <>  "as Location, local files, and env imports are still allowed.\n"

{-|
> canonicalize . canonicalize = canonicalize

> canonicalize (a <> b) = canonicalize (canonicalize a <> canonicalize b)
-}
class Semigroup path => Canonicalize path where
    canonicalize :: path -> path

-- |
-- >>> canonicalize (Directory {components = ["..",".."]})
-- Directory {components = ["..",".."]}
instance Canonicalize Directory where
    canonicalize (Directory []) = Directory []

    canonicalize (Directory ("." : components₀)) =
        canonicalize (Directory components₀)

    canonicalize (Directory (".." : components₀)) =
        case canonicalize (Directory components₀) of
            Directory [] ->
                Directory [ ".." ]
            Directory (".." : components₁) ->
                Directory (".." : ".." : components₁)
            Directory (_    : components₁) ->
                Directory components₁

    canonicalize (Directory (component : components₀)) =
        Directory (component : components₁)
      where
        Directory components₁ = canonicalize (Directory components₀)

instance Canonicalize File where
    canonicalize (File { directory, .. }) =
        File { directory = canonicalize directory, .. }

instance Canonicalize ImportType where
    canonicalize (Local prefix file) =
        Local prefix (canonicalize file)

    canonicalize (Remote (URL {..})) =
        Remote (URL { path = canonicalize path, headers = fmap (fmap canonicalize) headers, ..})

    canonicalize (Env name) =
        Env name

    canonicalize Missing =
        Missing

instance Canonicalize ImportHashed where
    canonicalize (ImportHashed hash importType) =
        ImportHashed hash (canonicalize importType)

instance Canonicalize Import where
    canonicalize (Import importHashed importMode) =
        Import (canonicalize importHashed) importMode

-- | Exception thrown when an integrity check fails
data HashMismatch = HashMismatch
    { expectedHash :: Dhall.Crypto.SHA256Digest
    , actualHash   :: Dhall.Crypto.SHA256Digest
    } deriving (Typeable)

instance Exception HashMismatch

instance Show HashMismatch where
    show HashMismatch{..} =
            "\n"
        <>  "\ESC[1;31mError\ESC[0m: " <> makeHashMismatchMessage expectedHash actualHash

makeHashMismatchMessage :: Dhall.Crypto.SHA256Digest -> Dhall.Crypto.SHA256Digest -> String
makeHashMismatchMessage expectedHash actualHash =
    "Import integrity check failed\n"
        <>  "\n"
        <>  "Expected hash:\n"
        <>  "\n"
        <>  "↳ " <> show expectedHash <> "\n"
        <>  "\n"
        <>  "Actual hash:\n"
        <>  "\n"
        <>  "↳ " <> show actualHash <> "\n"

-- | Construct the file path corresponding to a local import. If the import is
--   _relative_ then the resulting path is also relative.
localToPath :: MonadIO io => FilePrefix -> File -> io FilePath
localToPath = localToPathWith Directory.getHomeDirectory

localToPathWith :: MonadIO io => IO FilePath -> FilePrefix -> File -> io FilePath
localToPathWith getHomeDirectory prefix file_ = liftIO $ do
    let File {..} = file_

    let Directory {..} = directory

    prefixPath <- case prefix of
        Home ->
            getHomeDirectory

        Absolute ->
            return "/"

        Parent ->
            return ".."

        Here ->
            return "."

    let cs = map Text.unpack (file : components)

    let cons component dir = dir </> component

    return (foldr cons prefixPath cs)

-- | Given a `Local` import construct the corresponding unhashed `Chained`
--   import (interpreting relative path as relative to the current directory).
chainedFromLocalHere :: FilePrefix -> File -> ImportMode -> Chained
chainedFromLocalHere prefix file mode = Chained $
     Import (ImportHashed Nothing (Local prefix (canonicalize file))) mode

-- | Adjust the import mode of a chained import
chainedChangeMode :: ImportMode -> Chained -> Chained
chainedChangeMode mode (Chained (Import importHashed _)) =
    Chained (Import importHashed mode)

-- | Chain imports, also typecheck and normalize headers if applicable.
--
--   A URL import that would fetch is rejected here, before headers are
--   normalized and before either cache is consulted.
chainImport :: Chained -> Import -> StateT Status IO Chained
chainImport (Chained parent) child@(Import importHashed@(ImportHashed _ (Remote url)) _) = do
    rejectRemoteImport (canonicalize (parent <> child))
    url' <- normalizeHeadersIn url
    let child' = child { importHashed = importHashed { importType = Remote url' } }
    return (Chained (canonicalize (parent <> child')))

chainImport (Chained parent) child = do
    let chained = canonicalize (parent <> child)
    rejectRemoteImport chained
    return (Chained chained)

-- | Fail a URL import that would fetch when 'RejectRemoteImports' is set.
--
--   @as Location@ does not fetch.  A relative import chained onto a remote
--   parent is remote, and is rejected unless its mode is 'Location'.
rejectRemoteImport :: Import -> StateT Status IO ()
rejectRemoteImport (Import (ImportHashed _ (Remote url)) mode)
    | mode /= Location = do
        Status { _remoteImportMode, _stack } <- State.get
        case _remoteImportMode of
            AllowRemoteImports ->
                return ()
            RejectRemoteImports ->
                throwMissingImport
                    (Imported
                        _stack
                        (RemoteImportsDisabled
                            (Text.unpack (Core.pretty (url { headers = Nothing })))
                        )
                    )
rejectRemoteImport _ =
    return ()

-- | Load an import, resulting in a fully resolved, type-checked expression.
--   Unhashed Code imports may still be unnormalized ('TypecheckedOnly');
--   hashed Code imports are beta-normal ('AlreadyNormalized').
--   @loadImport@ handles the \"hot\" cache in @Status@ and defers to
--   @loadImportWithSemanticCache@ for imports that aren't in the @Status@
--   cache already.
loadImport :: Chained -> StateT Status IO LoadResult
loadImport import_ = do
    Status { _cache, _importHoles, _sharedEvaluation, _keepImportBodies } <- State.get

    case Dhall.Map.lookup import_ _importHoles of
        Just hole ->
            return (LoadHole hole)
        Nothing ->
            case Dhall.Map.lookup import_ _cache of
                Just sem -> do
                    -- A later Status may reuse `_cache` with empty
                    -- `_importBodies`.  Shared evaluation still needs a body
                    -- for the allocated reference.
                    restoreMerkleHash import_ sem
                    when _sharedEvaluation $ do
                        ref <- ensureImportRef import_
                        when _keepImportBodies $
                            rememberImportBody
                                ref
                                (retwin (Core.renote (importSemantics sem)))
                    return (LoadOk sem)
                Nothing -> do
                    logWhen _logImport LogImport ("Resolving " <> prettyChained import_)
                    loaded <- loadImportWithSemanticCache import_
                    case loaded of
                        LoadHole hole -> do
                            zoom importHoles (State.modify' (Dhall.Map.insert import_ hole))
                            return loaded
                        LoadOk sem0 -> do
                            sem <- attachEdgeHash import_ sem0
                            zoom cache (State.modify' (Dhall.Map.insert import_ sem))
                            when _sharedEvaluation $ do
                                ref <- ensureImportRef import_
                                when _keepImportBodies $
                                    rememberImportBody ref (retwin (Core.renote (importSemantics sem)))
                            return (LoadOk sem)

-- | Copy a cached edge hash back into '_merkleHashCache' when that map has
--   no entry.  A later 'Status' that reuses '_cache' starts with an empty
--   merkle map.
restoreMerkleHash :: Chained -> ImportSemantics -> StateT Status IO ()
restoreMerkleHash import_ ImportSemantics { importEdgeHash } =
    case importEdgeHash of
        Nothing ->
            return ()
        Just hash -> do
            Status { _merkleHashCache } <- State.get
            case Dhall.Map.lookup import_ _merkleHashCache of
                Just _ ->
                    return ()
                Nothing ->
                    zoom merkleHashCache
                        (State.modify' (Dhall.Map.insert import_ hash))

-- | Record the edge hash computed while this import was loaded.
attachEdgeHash :: Chained -> ImportSemantics -> StateT Status IO ImportSemantics
attachEdgeHash import_ sem = do
    Status { _merkleHashCache } <- State.get
    return sem { importEdgeHash = Dhall.Map.lookup import_ _merkleHashCache }

-- | The reference used for this import in the shared evaluation environment.
--   Allocated once per import.
ensureImportRef :: Chained -> StateT Status IO ImportRef
ensureImportRef chained = do
    Status { _importRefs, _importRefCount } <- State.get
    case Dhall.Map.lookup chained _importRefs of
        Just ref ->
            return ref
        Nothing -> do
            let ref = ImportRef _importRefCount
            State.modify' (\s -> s
                { _importRefCount = _importRefCount + 1
                , _importRefs = Dhall.Map.insert chained ref _importRefs
                })
            return ref

-- | Record the shared body unless a previous path already chose one.
rememberImportBody :: ImportRef -> Expr Src ImportRef -> StateT Status IO ()
rememberImportBody ref body = do
    Status { _importBodies, _keepImportBodies } <- State.get
    case Dhall.Map.lookup ref _importBodies of
        Just _ ->
            return ()
        Nothing ->
            when _keepImportBodies
                (zoom importBodies (State.modify' (Dhall.Map.insert ref body)))

-- | The value of a type-checked import, after substitutions and without notes.
--
--   Under 'normalizeLoaded' it is built from the twin, with each child
--   reference replaced by that child's value.  Otherwise it grafts the denoted
--   children into the parsed file, falling back to the inlined tree.  Both
--   avoid copying every child at every level of the import graph.
sharedImportValue
    :: Chained
    -> Expr Src Import
    -> Expr Src Void
    -> Expr Src ImportRef
    -> StateT Status IO (Expr Void Void)
sharedImportValue chained parsedImport resolvedExpr twinExpr = do
    Status { _sharedEvaluation } <- State.get

    if _sharedEvaluation
        then do
            ref <- ensureImportRef chained

            -- Denote first so that 'Core.denote' doesn't copy substitutions
            substitutedTwin <-
                applyStatusSubstitutions
                    (Core.renote (Core.denote twinExpr :: Expr Void ImportRef))

            rememberImportBody ref substitutedTwin

            children <-
                liftIO
                    (Exception.evaluate
                        (LazyIntMap.fromList (childValues twinExpr resolvedExpr)))

            liftIO (bindChildren children (noteFree substitutedTwin))
        else do
            substitutedParsed <- applyStatusSubstitutions parsedImport

            grafted <-
                Maybe.runMaybeT
                    (graftDenotedImports chained (Core.denote substitutedParsed))

            case grafted of
                Just expr -> return expr
                Nothing   -> fmap Core.denote (applyStatusSubstitutions resolvedExpr)

-- | The value of each child import, found by walking the twin and the inlined
--   expression together, since they have the same shape.
childValues :: Expr Src ImportRef -> Expr Src Void -> [(Int, Expr Void Void)]
childValues (Embed (ImportRef n)) value =
    [(n, noteFree value)]
childValues twin inlined
    | null twin =
        []
    | length twinChildren /= length inlinedChildren =
        error "childValues: the twin and the inlined expression differ in shape"
    | otherwise =
        concat (zipWith childValues twinChildren inlinedChildren)
  where
    twinChildren = toListOf Syntax.subExpressions twin

    inlinedChildren = toListOf Syntax.subExpressions inlined

-- | Replace each import reference by its child's value.
--
--   This is strict so that each reference holds only its own child, which a
--   lazy '>>=' would not guarantee.  Subterms without references are reused.
bindChildren
    :: LazyIntMap.IntMap (Expr Void Void)
    -> Expr Void ImportRef
    -> IO (Expr Void Void)
bindChildren children = go
  where
    go expression
        | null expression =
            return (dropImportRefs expression)
        | otherwise =
            Exception.evaluate =<< Syntax.subExpressionsWith onRef go expression

    onRef (ImportRef n) =
        case LazyIntMap.lookup n children of
            Just value -> return value
            Nothing    -> error "bindChildren: child import has no value"

-- | Replace the shared body.  Hashed imports do this with the normal form.
replaceImportBody :: ImportRef -> Expr Src ImportRef -> StateT Status IO ()
replaceImportBody ref body = do
    Status { _keepImportBodies } <- State.get
    when _keepImportBodies
        (zoom importBodies (State.modify' (Dhall.Map.insert ref body)))

-- | Reuse an import-free expression as a twin.
--
--   Valid only when the expression contains no 'Embed': the import parameter
--   is then phantom, so this is the same pointer with a different type.
retwin :: Expr s a -> Expr s ImportRef
retwin = unsafeCoerce

-- | Force an import result to a normal form when a later path requires one
--   (for example, semantic integrity checks for Code imports).
--
--   A custom normalizer still sees the inlined semantics.  Otherwise a shared
--   body is evaluated with 'normalizeLoaded' and then α-normalized.  A load
--   that did not build a twin falls back to normalizing the inlined tree.
ensureNormalized :: Chained -> ImportSemantics -> StateT Status IO ImportSemantics
ensureNormalized _ importSemantics@ImportSemantics
    { importNormalizationStatus = AlreadyNormalized } =
        return importSemantics
ensureNormalized import_ ImportSemantics { importSemantics, importEdgeHash } = do
    logWhen _logNF LogNF ("Normalizing " <> prettyChained import_)
    status@Status { _normalizer, _importRefs, _importBodies } <- State.get

    normalized <-
        case _normalizer of
            Just _ ->
                liftIO
                    (Exception.evaluate (Core.normalizeWith _normalizer importSemantics))
            Nothing ->
                case do
                    ref <- Dhall.Map.lookup import_ _importRefs
                    Dhall.Map.lookup ref _importBodies
                  of
                    Just twin ->
                        liftIO
                            ( Exception.evaluate
                                ( Core.alphaNormalize
                                    ( Core.denote (normalizeLoaded status twin)
                                        :: Expr Void Void
                                    )
                                )
                            )
                    Nothing ->
                        liftIO
                            (Exception.evaluate (Core.normalize importSemantics))

    let normalizedSemantics =
            ImportSemantics
                { importSemantics = normalized
                , importNormalizationStatus = AlreadyNormalized
                , importEdgeHash
                }

    zoom cache (State.modify' (Dhall.Map.insert import_ normalizedSemantics))

    return normalizedSemantics

-- | Load an import from the 'semantic cache'. Defers to
--   @loadImportWithSemisemanticCache@ for imports that aren't frozen (and
--   therefore not cached semantically), as well as those that aren't cached yet.
loadImportWithSemanticCache :: Chained -> StateT Status IO LoadResult
loadImportWithSemanticCache
  import_@(Chained (Import (ImportHashed Nothing _) _)) =
    loadImportWithSemisemanticCache import_

loadImportWithSemanticCache
  import_@(Chained (Import _ Location)) =
    loadImportWithSemisemanticCache import_

loadImportWithSemanticCache
  import_@(Chained (Import (ImportHashed (Just semanticHash) _) _)) = do
    Status { .. } <- State.get
    mCached <-
        case _semanticCacheMode of
            UseSemanticCache ->
                zoom cacheWarning (fetchFromSemanticCache _reportWarning semanticHash)
            IgnoreSemanticCache ->
                pure Nothing

    case mCached of
        Just bytesStrict -> do
            let actualHash = Dhall.Crypto.sha256Hash bytesStrict

            if semanticHash == actualHash
                then do
                    logWhen _logImport LogImport ("Semantic cache hit: " <> prettyChained import_)
                    let bytesLazy = Data.ByteString.Lazy.fromStrict bytesStrict

                    importSemantics <- case Dhall.Binary.decodeExpression bytesLazy of
                        Left  err -> throwMissingImport (Imported _stack err)
                        Right e   -> return e

                    return
                        ( LoadOk ImportSemantics
                            { importSemantics
                            , importNormalizationStatus = AlreadyNormalized
                            , importEdgeHash = Nothing
                            }
                        )
                else do
                    liftIO $ _reportWarning $ Text.pack $
                        makeHashMismatchMessage semanticHash actualHash
                        <> "\n"
                        <> "The interpreter will attempt to fix the cached import\n"
                    fetch


        Nothing -> fetch
    where
        fetch = do
            loaded0 <- loadImportWithSemisemanticCache import_
            sem0 <- case loaded0 of
                LoadHole hole ->
                    return (Left hole)
                LoadOk sem ->
                    return (Right sem)
            case sem0 of
                Left hole ->
                    return (LoadHole hole)
                Right sem0' -> do
                    Status { _verifySemanticHash } <- State.get
                    -- A hashed import is type-checked either way.  Checking
                    -- the hash also normalizes it, which the language server
                    -- defers until the user asks.
                    if _verifySemanticHash
                        then do
                            ImportSemantics{ importSemantics } <-
                                ensureNormalized import_ sem0'
                            finishHashed importSemantics
                        else return (LoadOk sem0')
        finishHashed importSemantics = do
            Status{ _reportWarning } <- State.get
            let bytes = encodeExpression (Core.alphaNormalize importSemantics)

            let actualHash = Dhall.Crypto.sha256Hash bytes

            let expectedHash = semanticHash

            if actualHash == expectedHash
                then do
                    zoom cacheWarning (writeToSemanticCache _reportWarning semanticHash bytes)

                else do
                    Status{ _stack } <- State.get

                    throwMissingImport (Imported _stack HashMismatch{..})

            -- The inlined result is the normal form.  Bind that, rather than
            -- the unnormalized twin recorded while resolving the file.
            Status { _sharedEvaluation } <- State.get
            when _sharedEvaluation $ do
                ref <- ensureImportRef import_
                replaceImportBody ref (retwin (Core.renote importSemantics))

            return
                ( LoadOk ImportSemantics
                    { importSemantics
                    , importNormalizationStatus = AlreadyNormalized
                    , importEdgeHash = Nothing
                    }
                )



-- Fetch encoded normal form from "semantic cache"
fetchFromSemanticCache
    :: (MonadState CacheWarning m, MonadCatch m, MonadIO m)
    => (Text -> IO ()) -> Dhall.Crypto.SHA256Digest
    -> m (Maybe Data.ByteString.ByteString)
fetchFromSemanticCache report expectedHash = Maybe.runMaybeT $ do
    cacheFile <- getCacheFile report "dhall" expectedHash
    True <- liftIO (Directory.doesFileExist cacheFile)
    liftIO (Data.ByteString.readFile cacheFile)

-- | Ensure that the given expression is present in the semantic cache. The
--   given expression should be alpha-beta-normal.
writeExpressionToSemanticCache :: Expr Void Void -> IO ()
writeExpressionToSemanticCache expression =
    -- Defaulting to not displaying the warning is for backwards compatibility
    -- with the old behavior
    State.evalStateT (writeToSemanticCache (\message -> Data.Text.IO.hPutStrLn stderr message) hash bytes) CacheWarned
  where
    bytes = encodeExpression expression

    hash = Dhall.Crypto.sha256Hash bytes

writeToSemanticCache
    :: (MonadState CacheWarning m, MonadCatch m, MonadIO m)
    => (Text -> IO ()) -> Dhall.Crypto.SHA256Digest
    -> Data.ByteString.ByteString
    -> m ()
writeToSemanticCache report hash bytes = do
    _ <- Maybe.runMaybeT $ do
        cacheFile <- getCacheFile report "dhall" hash
        liftIO (AtomicWrite.Binary.atomicWriteFile cacheFile bytes)
    return ()

-- | Apply 'Status' substitutions, resolving the map at most once per run.
--
--   Public 'Dhall.Substitution.substitute' re-resolves on every call. That
--   dominated as-code loads with a large Haskell-API map (once per imported
--   file). The raw map is fixed for the run, so we cache
--   'Dhall.Substitution.ResolvedSubstitutions' on 'Status'.
applyStatusSubstitutions
    :: Expr Src a -> StateT Status IO (Expr Src a)
applyStatusSubstitutions =
    applySubstitutions True

-- | As 'applyStatusSubstitutions', but keep source spans on substitution
--   values.  Used only to rebuild a type error.  Does not replace the
--   denoted cache that successful checks use.
applyAnnotatedSubstitutions
    :: Expr Src a -> StateT Status IO (Expr Src a)
applyAnnotatedSubstitutions =
    applySubstitutions False

applySubstitutions
    :: Bool -> Expr Src a -> StateT Status IO (Expr Src a)
applySubstitutions denote expression = do
    Status { _substitutions, _resolvedSubstitutions } <- State.get

    resolved <- case _resolvedSubstitutions of
        Just cached
            | denote ->
                return cached
        _ -> do
            let raw
                    | denote =
                        fmap Core.denote _substitutions
                    | otherwise =
                        _substitutions
                cached =
                    Dhall.Substitution.resolveSubstitutions raw

            when denote $
                State.modify'
                    (\s -> s { _resolvedSubstitutions = Just cached })

            return cached

    -- Substitution values are import-free.  'substituteMany' does not inspect
    -- an 'Embed' payload, so a twin can be coerced for the walk and back.
    let substituted =
            Dhall.Substitution.substituteMany
                resolved
                (unsafeCoerce expression :: Expr Src Void)
    return (unsafeCoerce substituted)

-- | Type-check a parsed import, leaving each child import as an 'Embed'.
--
--   The type of an 'Embed' is the type already stored for that import.  Its
--   value is the import's semantics, forced only when a @let@ or a conversion
--   needs it.  An unused arm of @?@ is dropped first: resolution already kept
--   only one arm, and the skipped arm is not in the cache.  Returns 'Nothing'
--   when a child of the kept arm has not been loaded, or when this check
--   fails.  The caller then type-checks the fully inlined expression, so a
--   reported error points at that expression.
--
--   Haskell-API substitutions are applied to this file before the check.
--   Those names live in 'Status', not in the starting context, so a parent
--   such as @./child.dhall : UserType@ would otherwise report @UserType@
--   unbound.
typecheckWithAlreadyCheckedImports
    :: Dhall.Context.Context (Expr Src Void)
    -> Expr Src Import
    -> StateT Status IO (Maybe (Either (TypeError Src Void) (Expr Src Void)))
typecheckWithAlreadyCheckedImports starting parsed = do
    checked <- typecheckWithAlreadyCheckedImportsBounded Nothing starting parsed
    return (fmap (fmap fst) checked)

-- | Like 'typecheckWithAlreadyCheckedImports', but quote the inferred type
--   under an optional byte budget.  The 'Bool' is 'True' when quoting was
--   cut short.
typecheckWithAlreadyCheckedImportsBounded
    :: Maybe Int
    -> Dhall.Context.Context (Expr Src Void)
    -> Expr Src Import
    -> StateT Status IO (Maybe (Either (TypeError Src Void) (Expr Src Void, Bool)))
typecheckWithAlreadyCheckedImportsBounded budget starting parsed = do
    Status { _stack } <- State.get
    let parent = NonEmpty.head _stack
    chosen <- chooseResolvedArm parent parsed
    available <- childrenCached parent chosen
    if not available
        then return Nothing
        else case startingTypingContext starting of
            Left err ->
                return (Just (Left err))
            Right _ -> do
                substituted <- applyStatusSubstitutions chosen
                prepared <- importCheckEnvironment parent substituted
                case prepared of
                    Nothing ->
                        return Nothing
                    Just (types, semantics)
                        | not (embedsHaveTypes types substituted) ->
                            return Nothing
                        | otherwise ->
                            case budget of
                                Nothing ->
                                    case Dhall.TypeCheck.typeWithImports
                                            (embedTyper types)
                                            semantics
                                            (unsafeCoerce starting)
                                            substituted of
                                        Left _ ->
                                            return Nothing
                                        Right typ ->
                                            return (importFreeTypeBounded (typ, False))
                                Just nbytes ->
                                    case Dhall.TypeCheck.typeWithImportsBounded
                                            nbytes
                                            (embedTyper types)
                                            semantics
                                            (unsafeCoerce starting)
                                            substituted of
                                        Left _ ->
                                            return Nothing
                                        Right quoted ->
                                            return (importFreeTypeBounded quoted)

-- | Type-check a parsed fragment in an existing typing context, leaving
--   each child import as an 'Embed'.  Returns 'Nothing' when a child has
--   not been loaded or the compositional check cannot run.
typecheckParsedInContext
    :: Dhall.TypeCheck.TypingContext Src
    -> Expr Src Import
    -> StateT Status IO (Maybe (Either (TypeError Src Void) (Expr Src Void)))
typecheckParsedInContext ctx parsed = do
    Status { _stack } <- State.get
    let parent = NonEmpty.head _stack
    chosen <- chooseResolvedArm parent parsed
    available <- childrenCached parent chosen
    if not available
        then return Nothing
        else do
            substituted <- applyStatusSubstitutions chosen
            prepared <- importCheckEnvironment parent substituted
            case prepared of
                Nothing ->
                    return Nothing
                Just (types, semantics)
                    | not (embedsHaveTypes types substituted) ->
                        return Nothing
                    | otherwise ->
                        case Dhall.TypeCheck.typeWithImportsContext
                                (embedTyper types)
                                semantics
                                ctx
                                substituted of
                            Left _ ->
                                -- A type error here may still mention an import.
                                -- The caller falls back to the inlined checker,
                                -- which reports the same error without imports.
                                return Nothing
                            Right typ ->
                                return (importFreeType typ)

-- | 'typecheckWithAlreadyCheckedImports' for the root expression, falling
--   back to 'Dhall.TypeCheck.typeWith' of the inlined tree.
typecheckLoaded
    :: Expr Src Import
    -> Expr Src Void
    -> StateT Status IO (Either (TypeError Src Void) (Expr Src Void))
typecheckLoaded parsed inlined = do
    checked <- typecheckLoadedBounded Nothing parsed inlined
    return (fmap fst checked)

-- | Like 'typecheckLoaded', but quote the inferred type under an optional
--   byte budget.  The 'Bool' is 'True' when quoting was cut short.
typecheckLoadedBounded
    :: Maybe Int
    -> Expr Src Import
    -> Expr Src Void
    -> StateT Status IO (Either (TypeError Src Void) (Expr Src Void, Bool))
typecheckLoadedBounded budget parsed inlined = do
    Status { _startingContext } <- State.get
    checked <-
        typecheckWithAlreadyCheckedImportsBounded budget _startingContext parsed
    case checked of
        Just (Right quoted) ->
            return (Right quoted)
        Just (Left err) ->
            return (Left err)
        Nothing ->
            case budget of
                Nothing ->
                    return
                        ( fmap
                            (\typ -> (typ, False))
                            (Dhall.TypeCheck.typeWith _startingContext inlined)
                        )
                Just nbytes ->
                    case startingTypingContext _startingContext of
                        Left err ->
                            return (Left err)
                        Right ctx ->
                            return
                                (Dhall.TypeCheck.typeWithContextBounded
                                    nbytes
                                    ctx
                                    inlined
                                )

importFreeType
    :: Expr Src Import
    -> Maybe (Either (TypeError Src Void) (Expr Src Void))
importFreeType typ =
    fmap (fmap fst) (importFreeTypeBounded (typ, False))

importFreeTypeBounded
    :: (Expr Src Import, Bool)
    -> Maybe (Either (TypeError Src Void) (Expr Src Void, Bool))
importFreeTypeBounded (typ, cut) =
    case traverse (const Nothing) typ of
        Just typ' ->
            Just (Right (typ', cut))
        Nothing ->
            Nothing

-- | Types and import-free semantics for every 'Embed' in this file.
importCheckEnvironment
    :: Chained
    -> Expr Src Import
    -> StateT Status IO
        (Maybe (Map.Map Import (Expr Src Void), Map.Map Import (Expr Void Import)))
importCheckEnvironment parent expr = do
    rows <- mapM (importRow parent) (importsOf expr)
    case sequence rows of
        Nothing ->
            return Nothing
        Just entries ->
            return
                ( Just
                    ( Map.fromList [(imp, typ) | (imp, typ, _) <- entries]
                    , Map.fromList [(imp, unsafeCoerce sem) | (imp, _, sem) <- entries]
                    )
                )
  where
    importRow parentImport imp = do
        child <- chainImport parentImport imp
        Status { _cache } <- State.get
        case Dhall.Map.lookup child _cache of
            Nothing ->
                return Nothing
            Just sem -> do
                typ <- cachedImportType child sem
                return (Just (imp, typ, importSemantics sem))

-- | Type of an import already loaded for this file.
--
--   The compositional checkers return 'Nothing' before calling this when an
--   import is missing from @types@, so a missing import is not given type
--   @Type@.
embedTyper :: Map.Map Import (Expr Src Void) -> Dhall.TypeCheck.Typer Import
embedTyper types imp =
    case Map.lookup imp types of
        Just typ ->
            unsafeCoerce typ
        Nothing ->
            Core.internalError "embedTyper: import is missing from the type map"

startingTypingContext
    :: Dhall.Context.Context (Expr Src Void)
    -> Either (TypeError Src Void) (Dhall.TypeCheck.TypingContext Src)
startingTypingContext context =
    foldM
        (\ctx (name, typ) -> Dhall.TypeCheck.extendBinder name typ ctx)
        Dhall.TypeCheck.emptyTypingContext
        (reverse (Dhall.Context.toList context))

-- | Keep the arm of @?@ that resolution kept.
--
--   The parsed expression still contains both arms.  When resolution recorded
--   which arm it kept, that record is used.  Otherwise the arm that loaded is
--   the one whose imports are all in the cache.  Checking the other arm would
--   require imports that were never fetched, and the caller would then
--   type-check the inlined file instead.
chooseResolvedArm :: Chained -> Expr Src Import -> StateT Status IO (Expr Src Import)
chooseResolvedArm parent (Note src expr) = do
    Status { _resolvedAlts } <- State.get
    case (Core.shallowDenote expr, Dhall.Map.lookup src _resolvedAlts) of
        (ImportAlt left _, Just KeptLeftArm) ->
            Note src <$> chooseResolvedArm parent left
        (ImportAlt _ right, Just KeptRightArm) ->
            Note src <$> chooseResolvedArm parent right
        _ ->
            Note src <$> chooseResolvedArm parent expr
chooseResolvedArm parent (ImportAlt left right) = do
    chosenLeft <- chooseResolvedArm parent left
    ready <- childrenCached parent chosenLeft
    if ready
        then return chosenLeft
        else chooseResolvedArm parent right
chooseResolvedArm parent expr =
    Syntax.subExpressions (chooseResolvedArm parent) expr

childrenCached :: Chained -> Expr Src Import -> StateT Status IO Bool
childrenCached parent expr = do
    Status { _cache } <- State.get
    let embeds = importsOf expr
    chained <- mapM (chainImport parent) embeds
    return (all (`Dhall.Map.member` _cache) chained)

importsOf :: Expr Src Import -> [Import]
importsOf (Embed imp) = [imp]
importsOf (Note _ e) = importsOf e
importsOf e = concatMap importsOf (toListOf Syntax.subExpressions e)

-- | Whether every import in this expression has a type in the map.
embedsHaveTypes :: Map.Map Import (Expr Src Void) -> Expr Src Import -> Bool
embedsHaveTypes types expr =
    all (`Map.member` types) (importsOf expr)

-- | Remember which arm of @?@ resolution kept, when that alternative has a
--   source span.
recordResolvedAlt :: ResolvedAltArm -> StateT Status IO ()
recordResolvedAlt arm = do
    Status { _resolvingAltSrc } <- State.get
    case _resolvingAltSrc of
        Nothing ->
            return ()
        Just src ->
            State.modify'
                (\s -> s { _resolvedAlts = Dhall.Map.insert src arm (_resolvedAlts s) })

-- | Reuse the type of the one import this file contains.
--
--   Does not type-check the inlined child.  The child was loaded first, so
--   its type is already in '_importTypes' when this file is a cache hit or a
--   fresh single-import shortcut.
storeChildImportType :: Import -> StateT Status IO ()
storeChildImportType imp = do
    Status { _stack, _importTypes } <- State.get
    let here = NonEmpty.head _stack
    child <- chainImport here imp
    case Dhall.Map.lookup child _importTypes of
        Nothing ->
            return ()
        Just typ ->
            zoom importTypes (State.modify' (Dhall.Map.insert here typ))

-- | A tag-1 hit has no stored type.  Infer it from the children and, when
--   that succeeds, replace the empty marker with the type.
recomputeWellTypedHit
    :: Dhall.Crypto.SHA256Digest
    -> Expr Src Import
    -> Expr Src ImportHole
    -> Expr Src ImportRef
    -> StateT Status IO LoadResult
recomputeWellTypedHit semisemanticHash parsedImport resolvedExpr twinExpr = do
    case Core.shallowDenote parsedImport of
        Embed imp ->
            storeChildImportType imp
        _ ->
            storeCompositionalImportType parsedImport
    writeCurrentImportType semisemanticHash
    finishTypecheckedImport parsedImport resolvedExpr twinExpr

-- | Semantics of a type-checked file, sharing each child that is already
--   denoted.  Denoting the inlined tree instead would copy those children.
finishTypecheckedImport
    :: Expr Src Import
    -> Expr Src ImportHole
    -> Expr Src ImportRef
    -> StateT Status IO LoadResult
finishTypecheckedImport parsedImport resolvedExpr twinExpr = do
    Status { _stack } <- State.get

    semantics <-
        sharedImportValue
            (NonEmpty.head _stack)
            parsedImport
            (holeFree resolvedExpr)
            twinExpr

    return
        ( LoadOk ImportSemantics
            { importSemantics = semantics
            , importNormalizationStatus = TypecheckedOnly
            , importEdgeHash = Nothing
            }
        )

-- | Replace each import with that import's denoted semantics.
--
--   Fails when a child was not loaded, so the caller can denote the inlined
--   tree instead.
graftDenotedImports
    :: Chained
    -> Expr s Import
    -> Maybe.MaybeT (StateT Status IO) (Expr s Void)
graftDenotedImports parent =
    Syntax.subExpressionsWith replace (graftDenotedImports parent)
  where
    replace imp = do
        child <- lift (chainImport parent imp)
        Status { _cache } <- lift State.get
        case Dhall.Map.lookup child _cache of
            Nothing ->
                empty
            Just sem ->
                return (Core.renote (importSemantics sem))

-- | Write this file's type when we have one.  Otherwise record that it
--   type-checks, which is all an older cache entry stored.
writeCurrentImportType :: Dhall.Crypto.SHA256Digest -> StateT Status IO ()
writeCurrentImportType semisemanticHash = do
    Status { _stack, _importTypes, _reportWarning } <- State.get
    let payload =
            case Dhall.Map.lookup (NonEmpty.head _stack) _importTypes of
                Just typ ->
                    SemisemanticCachedType
                        (encodeExpression (Core.denote typ :: Expr Void Void))
                Nothing ->
                    SemisemanticWellTyped
    zoom cacheWarning
        (writeToSemisemanticCache _reportWarning semisemanticHash payload)

decodeCachedType :: Data.ByteString.ByteString -> Maybe (Expr Src Void)
decodeCachedType bytesStrict =
    case Dhall.Binary.decodeExpression (Data.ByteString.Lazy.fromStrict bytesStrict) of
        Left _ ->
            Nothing
        Right expr ->
            Just (Core.renote expr)

-- | Type-check this file from the types of its children and store the result.
--
--   A failure leaves the map unchanged.  On a cache hit the file is already
--   known to type-check.
storeCompositionalImportType :: Expr Src Import -> StateT Status IO ()
storeCompositionalImportType parsedImport = do
    Status { _startingContext, _stack } <- State.get
    logWhen _logTypecheck LogTypecheck ("Typechecking " <> prettyChained (NonEmpty.head _stack))
    checked <- typecheckWithAlreadyCheckedImports _startingContext parsedImport
    case checked of
        Just (Right inferred) ->
            zoom importTypes
                (State.modify' (Dhall.Map.insert (NonEmpty.head _stack) inferred))
        _ ->
            return ()

cachedImportType
    :: Chained
    -> ImportSemantics
    -> StateT Status IO (Expr Src Void)
cachedImportType chained ImportSemantics { importSemantics = sem } = do
    Status { _importTypes, _startingContext } <- State.get
    case Dhall.Map.lookup chained _importTypes of
        Just typ ->
            return typ
        Nothing ->
            case Dhall.TypeCheck.typeWith _startingContext (Core.renote sem :: Expr Src Void) of
                -- A placeholder is not a type error to print on stderr.  Wrap
                -- it like every other import failure so the collector can
                -- substitute a placeholder instead of killing the process.
                Left err -> do
                    Status { _stack } <- State.get
                    throwMissingImport (Imported _stack err)
                Right typ -> do
                    let denoted = Core.denote typ
                    zoom importTypes (State.modify' (Dhall.Map.insert chained denoted))
                    return denoted

-- Check the "semi-semantic" disk cache, otherwise typecheck from scratch.
--
-- For Code imports without an integrity hash, the cache key is a hash of this
-- file's syntax plus hashes of the files it imports (see
-- 'computeMerkleSemisemanticHash'). A hit is the inferred type (tag 3) or a
-- one-byte "already type-checked" marker (tag 1). Both return
-- 'TypecheckedOnly'. A tag-1 hit infers the type from the children and
-- rewrites the entry as tag 3 when that type is available.
--
-- Those entries live under @dhall-haskell-v2/@, not the older
-- @dhall-haskell/@ directory, because the keys and stored values are not
-- compatible with the previous cache format.
loadImportWithSemisemanticCache
  :: Chained -> StateT Status IO LoadResult
loadImportWithSemisemanticCache
    import_@(Chained (Import (ImportHashed _ importType) Code)) = do
    text <- fetchFresh importType
    Status {..} <- State.get

    path <- case importType of
        Local prefix file -> liftIO $ do
            path <- localToPathWith _getHomeDirectory prefix file
            absolutePath <- Directory.makeAbsolute path
            return absolutePath
        Remote url -> do
            let urlText = Core.pretty (url { headers = Nothing })
            return (Text.unpack urlText)
        Env env -> return $ Text.unpack env
        Missing -> throwM (MissingImports [])

    parsedImport <- case exprFromTextWith _parserImplementation path text of
        Left err   -> throwMissingImport (Imported _stack err)
        Right expr -> return expr

    Status { _collectedImportErrors = errorsBefore, _embeddedHoleCount = holesBefore } <-
        State.get
    (resolvedExpr, twinExpr, _) <- resolveImports parsedImport
    Status
        { _importErrorMode
        , _insideImportAlt
        , _collectedImportErrors = errorsAfter
        , _embeddedHoleCount = holesAfter
        } <- State.get
    -- A nested file that recorded import errors, or that inlined a hole from
    -- an earlier import, is not type-checked or cached.  Those errors are
    -- already in the list, so this import becomes a hole instead of a second
    -- message.  Returning it here keeps the sources recorded for this import.
    -- The hole count matters when the failed import was a cache hit: the
    -- error list does not grow, but resolving it still embeds the hole.
    if _importErrorMode == CollectErrors
        && not _insideImportAlt
        && (length errorsAfter /= length errorsBefore
            || holesAfter /= holesBefore)
        then do
            hole <- nextPlaceholder
            return (LoadHole hole)
        else do
            Status {..} <- State.get

            -- Cache key: this file's syntax, hashes of its imports, and hashes of the
            -- starting context and substitutions. See
            -- https://github.com/dhall-lang/dhall-haskell/issues/1098
            semisemanticHash <- computeMerkleSemisemanticHash import_ parsedImport

            zoom merkleHashCache
                (State.modify' (Dhall.Map.insert import_ semisemanticHash))

            mCached <-
                zoom cacheWarning
                    (fetchFromSemisemanticCache _reportWarning semisemanticHash)

            importSemantics0 <- case mCached of
                Just (SemisemanticCachedType bytesStrict) -> do
                    case decodeCachedType bytesStrict of
                        Nothing ->
                            recomputeWellTypedHit
                                semisemanticHash
                                parsedImport
                                resolvedExpr
                                twinExpr
                        Just typ -> do
                            logWhen _logImport LogImport ("Semisemantic cache hit (typecheck skipped): " <> prettyChained import_)
                            Status { _stack = stackHere } <- State.get
                            zoom importTypes
                                (State.modify'
                                    (Dhall.Map.insert (NonEmpty.head stackHere) typ))
                            finishTypecheckedImport parsedImport resolvedExpr twinExpr

                Just SemisemanticWellTyped -> do
                    -- A tag-1 hit stored no type.  `recomputeWellTypedHit`
                    -- may still type-check this file from its children.
                    logWhen _logImport LogImport ("Semisemantic cache hit: " <> prettyChained import_)
                    recomputeWellTypedHit
                        semisemanticHash
                        parsedImport
                        resolvedExpr
                        twinExpr

                -- Missing, corrupt, or unrecognized payload: miss path.
                _ -> do
                    substitutedExpr <-
                        applyStatusSubstitutions
                            (unsafeCoerce resolvedExpr :: Expr Src Void)

                    case Core.shallowDenote parsedImport of
                        Embed imp -> do
                            storeChildImportType imp
                            writeCurrentImportType semisemanticHash
                            finishTypecheckedImport parsedImport resolvedExpr twinExpr

                        _ -> do
                            logWhen _logTypecheck LogTypecheck ("Typechecking " <> prettyChained import_)
                            checked <- typecheckWithAlreadyCheckedImports _startingContext parsedImport
                            typ <- case checked of
                                Just result -> return result
                                Nothing ->
                                    case Dhall.TypeCheck.typeWith _startingContext substitutedExpr of
                                        Right inferred ->
                                            return (Right inferred)
                                        Left _ -> do
                                            annotated <-
                                                applyAnnotatedSubstitutions
                                                    (holeFree resolvedExpr)
                                            return
                                                (Dhall.TypeCheck.typeWith
                                                    _startingContext
                                                    annotated
                                                )
                            case typ of
                                Left  err -> throwMissingImport (Imported _stack err)
                                Right inferred -> do
                                    Status { _stack = stackHere } <- State.get
                                    zoom importTypes
                                        (State.modify'
                                            (Dhall.Map.insert (NonEmpty.head stackHere) inferred))
                                    return ()

                            writeCurrentImportType semisemanticHash

                            finishTypecheckedImport parsedImport resolvedExpr twinExpr

            return importSemantics0

-- `as Text` and `as Bytes` imports aren't cached since they are well-typed and
-- normal by construction
loadImportWithSemisemanticCache import_@(Chained (Import (ImportHashed _ importType) RawText)) = do
    text <- fetchFresh importType

    -- importSemantics is alpha-beta-normal by construction!
    let importSemantics = TextLit (Chunks [] text)

    let edgeHash = Dhall.Crypto.sha256Hash (Encoding.encodeUtf8 text)

    zoom merkleHashCache (State.modify' (Dhall.Map.insert import_ edgeHash))

    return
        ( LoadOk ImportSemantics
            { importSemantics
            , importNormalizationStatus = AlreadyNormalized
            , importEdgeHash = Nothing
            }
        )
loadImportWithSemisemanticCache import_@(Chained (Import (ImportHashed _ importType) RawBytes)) = do
    bytes <- fetchBytes importType

    -- importSemantics is alpha-beta-normal by construction!
    let importSemantics = BytesLit bytes

    let edgeHash = Dhall.Crypto.sha256Hash bytes

    zoom merkleHashCache (State.modify' (Dhall.Map.insert import_ edgeHash))

    return
        ( LoadOk ImportSemantics
            { importSemantics
            , importNormalizationStatus = AlreadyNormalized
            , importEdgeHash = Nothing
            }
        )

-- `as Location` imports aren't cached since they are well-typed and normal by
-- construction
loadImportWithSemisemanticCache import_@(Chained (Import (ImportHashed _ importType) Location)) = do
    let locationType = Union $ Dhall.Map.fromList
            [ ("Environment", Just Text)
            , ("Remote", Just Text)
            , ("Local", Just Text)
            , ("Missing", Nothing)
            ]

    -- importSemantics is alpha-beta-normal by construction!
    let importSemantics = case importType of
            Missing -> Field locationType $ Core.makeFieldSelection  "Missing"
            local@(Local _ _) ->
                App (Field locationType $ Core.makeFieldSelection "Local")
                  (TextLit (Chunks [] (Core.pretty local)))
            remote_@(Remote _) ->
                App (Field locationType $ Core.makeFieldSelection "Remote")
                  (TextLit (Chunks [] (Core.pretty remote_)))
            Env env ->
                App (Field locationType $ Core.makeFieldSelection "Environment")
                  (TextLit (Chunks [] (Core.pretty env)))

    let edgeHash = Dhall.Crypto.sha256Hash (encodeExpression importSemantics)

    zoom merkleHashCache (State.modify' (Dhall.Map.insert import_ edgeHash))

    return
        ( LoadOk ImportSemantics
            { importSemantics
            , importNormalizationStatus = AlreadyNormalized
            , importEdgeHash = Nothing
            }
        )

data SemisemanticPayload
    = SemisemanticWellTyped
    -- ^ Tag 1.  The file type-checks, and the type is not in the entry.
    | SemisemanticCachedType Data.ByteString.ByteString
    -- ^ Tag 3.  CBOR of the denoted inferred type.  Tag 1 entries still decode.

semisemanticTypedTag :: Data.ByteString.ByteString
semisemanticTypedTag = Data.ByteString.singleton 1

semisemanticTypeTag :: Data.ByteString.ByteString
semisemanticTypeTag = Data.ByteString.singleton 3

encodeSemisemanticPayload :: SemisemanticPayload -> Data.ByteString.ByteString
encodeSemisemanticPayload SemisemanticWellTyped =
    semisemanticTypedTag
encodeSemisemanticPayload (SemisemanticCachedType bytes) =
    semisemanticTypeTag <> bytes

decodeSemisemanticPayload
    :: Data.ByteString.ByteString -> Maybe SemisemanticPayload
decodeSemisemanticPayload bytes =
    case Data.ByteString.uncons bytes of
        Just (1, rest)
            | Data.ByteString.null rest ->
                Just SemisemanticWellTyped
        Just (3, rest)
            | not (Data.ByteString.null rest) ->
                Just (SemisemanticCachedType rest)
        _ ->
            Nothing

-- | Directory under @$XDG_CACHE_HOME@ (usually @~/.cache@) for Code imports
-- without integrity checks.
--
-- The older semisemantic cache used @dhall-haskell/@ and stored a full normal
-- form keyed by a hash of the fully resolved expression. This folder uses a
-- different key and a different payload, so the files must not be mixed. The
-- @-v2@ suffix is only a directory name to keep the two layouts apart.
semisemanticCacheDirectory :: FilePath
semisemanticCacheDirectory = "dhall-haskell-v2"

-- | Edge hash of a child import for building a parent's merkle key.
--
-- Prefer the integrity hash when the import is frozen. Otherwise use a
-- previously computed merkle hash, or a path-stable sentinel if the child was
-- not loaded (e.g. the unused side of an @ImportAlt@).
edgeHashOf :: Chained -> StateT Status IO Dhall.Crypto.SHA256Digest
edgeHashOf child =
    case hash (importHashed (chainedImport child)) of
        Just integrityHash ->
            return integrityHash
        Nothing -> do
            Status { _merkleHashCache } <- State.get

            case Dhall.Map.lookup child _merkleHashCache of
                Just merkleHash ->
                    return merkleHash
                Nothing ->
                    return
                        ( Dhall.Crypto.sha256Hash
                            ( Encoding.encodeUtf8
                                (Core.pretty (chainedImport child))
                            )
                        )

replaceEmbedsWithEdgeHashes
    :: Chained
    -> Expr Void Import
    -> StateT Status IO (Expr Void Void)
replaceEmbedsWithEdgeHashes parent =
    Syntax.subExpressionsWith
        (\childImport -> do
            child <- chainImport parent childImport
            edgeHash <- edgeHashOf child
            return (BytesLit (Dhall.Crypto.unSHA256Digest edgeHash))
        )
        (replaceEmbedsWithEdgeHashes parent)

fingerprintStartingContext
    :: Dhall.Context.Context (Expr Src Void) -> Dhall.Crypto.SHA256Digest
fingerprintStartingContext context =
    hashExpression
        ( RecordLit
            ( Dhall.Map.fromList
                [ (name, Core.makeRecordField (Core.denote value))
                | (name, value) <- Dhall.Context.toList context
                ]
            )
        )

fingerprintSubstitutions
    :: Dhall.Substitution.Substitutions Src Void -> Dhall.Crypto.SHA256Digest
fingerprintSubstitutions substitutionMap =
    hashExpression
        ( RecordLit
            ( fmap Core.makeRecordField
                (fmap Core.denote substitutionMap)
            )
        )

-- | Hash used as the on-disk cache key for a Code import with no integrity
-- check: this file's denoted syntax, with each import replaced by that
-- import's hash, plus hashes of the starting context and substitutions.
computeMerkleSemisemanticHash
    :: Chained
    -> Expr Src Import
    -> StateT Status IO Dhall.Crypto.SHA256Digest
computeMerkleSemisemanticHash parent parsedImport = do
    let denotedParsed = Core.denote parsedImport

    skeleton <- replaceEmbedsWithEdgeHashes parent denotedParsed

    let skeletonHash = hashExpression skeleton

    (contextHash, substitutionsHash) <- memoizedMerkleFingerprints

    return
        ( Dhall.Crypto.sha256Hash
            ( Dhall.Crypto.unSHA256Digest skeletonHash
           <> Dhall.Crypto.unSHA256Digest contextHash
           <> Dhall.Crypto.unSHA256Digest substitutionsHash
            )
        )

memoizedMerkleFingerprints
    :: StateT Status IO (Dhall.Crypto.SHA256Digest, Dhall.Crypto.SHA256Digest)
memoizedMerkleFingerprints = do
    Status {..} <- State.get

    contextHash <- case _merkleContextFingerprint of
        Just cached ->
            return cached
        Nothing -> do
            let hashed = fingerprintStartingContext _startingContext
            State.modify' (\s -> s { _merkleContextFingerprint = Just hashed })
            return hashed

    substitutionsHash <- case _merkleSubstitutionsFingerprint of
        Just cached ->
            return cached
        Nothing -> do
            let hashed = fingerprintSubstitutions _substitutions
            State.modify' (\s -> s { _merkleSubstitutionsFingerprint = Just hashed })
            return hashed

    return (contextHash, substitutionsHash)

fetchFromSemisemanticCache
    :: (MonadState CacheWarning m, MonadCatch m, MonadIO m)
    => (Text -> IO ()) -> Dhall.Crypto.SHA256Digest
    -> m (Maybe SemisemanticPayload)
fetchFromSemisemanticCache report semisemanticHash = Maybe.runMaybeT $ do
    cacheFile <- getCacheFile report semisemanticCacheDirectory semisemanticHash
    True <- liftIO (Directory.doesFileExist cacheFile)
    bytes <- liftIO (Data.ByteString.readFile cacheFile)
    Maybe.MaybeT (return (decodeSemisemanticPayload bytes))

writeToSemisemanticCache
    :: (MonadState CacheWarning m, MonadCatch m, MonadIO m)
    => (Text -> IO ()) -> Dhall.Crypto.SHA256Digest
    -> SemisemanticPayload
    -> m ()
writeToSemisemanticCache report semisemanticHash payload = do
    _ <- Maybe.runMaybeT $ do
        cacheFile <- getCacheFile report semisemanticCacheDirectory semisemanticHash
        liftIO
            ( AtomicWrite.Binary.atomicWriteFile
                cacheFile
                (encodeSemisemanticPayload payload)
            )
    return ()

-- | Fetch source code directly from disk/network
fetchFresh :: ImportType -> StateT Status IO Text
fetchFresh (Local prefix file) = do
    Status { _stack, _getHomeDirectory } <- State.get
    path <- liftIO $ localToPathWith _getHomeDirectory prefix file
    exists <- liftIO $ Directory.doesFileExist path
    if exists
        then do
            text <- liftIO $ Data.Text.IO.readFile path
            recordFetched (Text.pack path) text
            return text
        else throwMissingImport (Imported _stack (MissingFile path))

fetchFresh (Remote url) = do
    logWhen _logImport LogImport ("Fetching " <> Core.pretty (url { headers = Nothing }))
    Status { _remote } <- State.get
    text <- _remote url
    recordFetched (Core.pretty (url { headers = Nothing })) text
    return text

fetchFresh (Env env) = do
    Status { _stack } <- State.get
    x <- liftIO $ System.Environment.lookupEnv (Text.unpack env)
    case x of
        Just string -> do
            let text = Text.pack string
            recordFetched ("env:" <> env) text
            return text
        Nothing ->
                throwMissingImport (Imported _stack (MissingEnvironmentVariable env))

fetchFresh Missing = throwM (MissingImports [])

-- | Like `fetchFresh`, except for `Dhall.Syntax.Expr.Bytes`
fetchBytes :: ImportType -> StateT Status IO ByteString
fetchBytes (Local prefix file) = do
    Status { _stack, _getHomeDirectory } <- State.get
    path <- liftIO $ localToPathWith _getHomeDirectory prefix file
    exists <- liftIO $ Directory.doesFileExist path
    if exists
        then liftIO $ Data.ByteString.readFile path
        else throwMissingImport (Imported _stack (MissingFile path))

fetchBytes (Remote url) = do
    logWhen _logImport LogImport ("Fetching " <> Core.pretty (url { headers = Nothing }))
    Status { _remoteBytes } <- State.get
    _remoteBytes url

fetchBytes (Env env) = do
    Status { _stack } <- State.get
    x <- liftIO $ System.Environment.lookupEnv (Text.unpack env)
    case x of
        Just string ->
            return (Encoding.encodeUtf8 (Text.pack string))
        Nothing ->
            throwMissingImport (Imported _stack (MissingEnvironmentVariable env))
fetchBytes Missing = throwM (MissingImports [])

-- | Fetch the text contents of a URL
fetchRemote :: URL -> StateT Status IO Data.Text.Text
#ifndef WITH_HTTP
fetchRemote (url@URL { headers = maybeHeadersExpression }) = do
    let maybeHeaders = fmap toHeaders maybeHeadersExpression
    let urlString = Text.unpack (Core.pretty url)
    Status { _stack } <- State.get
    throwMissingImport (Imported _stack (CannotImportHTTPURL urlString maybeHeaders))
#else
fetchRemote url = do
    zoom remote (State.put fetchFromHTTP)
    fetchFromHTTP url
  where
    fetchFromHTTP :: URL -> StateT Status IO Data.Text.Text
    fetchFromHTTP (url'@URL { headers = maybeHeadersExpression }) = do
        let maybeHeaders = fmap toHeaders maybeHeadersExpression
        fetchFromHttpUrl url' maybeHeaders
#endif

-- | Fetch the text contents of a URL
fetchRemoteBytes :: URL -> StateT Status IO Data.ByteString.ByteString
#ifndef WITH_HTTP
fetchRemoteBytes (url@URL { headers = maybeHeadersExpression }) = do
    let maybeHeaders = fmap toHeaders maybeHeadersExpression
    let urlString = Text.unpack (Core.pretty url)
    Status { _stack } <- State.get
    throwMissingImport (Imported _stack (CannotImportHTTPURL urlString maybeHeaders))
#else
fetchRemoteBytes url = do
    zoom remoteBytes (State.put fetchFromHTTP)
    fetchFromHTTP url
  where
    fetchFromHTTP :: URL -> StateT Status IO Data.ByteString.ByteString
    fetchFromHTTP (url'@URL { headers = maybeHeadersExpression }) = do
        let maybeHeaders = fmap toHeaders maybeHeadersExpression
        fetchFromHttpUrlBytes url' maybeHeaders
#endif

getCacheFile
    :: (MonadCatch m, Alternative m, MonadState CacheWarning m, MonadIO m)
    => (Text -> IO ()) -> FilePath -> Dhall.Crypto.SHA256Digest -> m FilePath
getCacheFile report cacheName hash = do
    cacheDirectory <- getOrCreateCacheDirectory report cacheName

    let cacheFile = cacheDirectory </> ("1220" <> show hash)

    return cacheFile

getOrCreateCacheDirectory
    :: (MonadCatch m, Alternative m, MonadState CacheWarning m, MonadIO m)
    => (Text -> IO ()) -> FilePath -> m FilePath
getOrCreateCacheDirectory report cacheName = do
    let warn message = do
            cacheWarningStatus <- State.get

            case cacheWarningStatus of
                CacheWarned    -> liftIO (report (Text.pack message))
                CacheNotWarned -> return ()

            State.put CacheWarned

            empty

    let handler action dir (ioex :: IOException) = do
            let ioExMsg =
                     "When trying to " <> action <> ":\n"
                  <> "\n"
                  <> "↳ " <> dir <> "\n"
                  <> "\n"
                  <> "... the following exception was thrown:\n"
                  <> "\n"
                  <> "↳ " <> show ioex <> "\n"

            warn ioExMsg

    let setPermissions dir = do
            let private = transform Directory.emptyPermissions
                    where
                        transform =
                            Directory.setOwnerReadable   True
                          . Directory.setOwnerWritable   True
                          . Directory.setOwnerSearchable True

            catch
                (liftIO (Directory.setPermissions dir private))
                (handler "correct the permissions for" dir)

    let assertPermissions dir = do
            let accessible path =
                    Directory.readable   path
                 && Directory.writable   path
                 && Directory.searchable path

            permissions <-
                catch (liftIO (Directory.getPermissions dir))
                      (handler "get permissions of" dir)

            if accessible permissions
                then
                    return ()
                else do
                    let render f = if f permissions then "✓" else "✗"
                    let message =
                             "The directory:\n"
                          <> "\n"
                          <> "↳ " <> dir <> "\n"
                          <> "\n"
                          <> "... does not give you permission to read, write, or search files.\n\n"
                          <> "\n"
                          <> "The directory's current permissions are:\n"
                          <> "\n"
                          <> "• " <> render Directory.readable <> " readable\n"
                          <> "• " <> render Directory.writable <> " writable\n"
                          <> "• " <> render Directory.searchable <> " searchable\n"

                    warn message

    let existsDirectory dir =
            catch (liftIO (Directory.doesDirectoryExist dir))
                  (handler "check the existence of" dir)

    let existsFile path =
            catch (liftIO (Directory.doesFileExist path))
                  (handler "check the existence of" path)

    let createDirectory dir =
            catch (liftIO (Directory.createDirectory dir))
                  (handler "create" dir)

    let assertDirectory dir = do
            existsDir <- existsDirectory dir

            if existsDir
                then
                    assertPermissions dir

                else do
                    existsFile' <- existsFile dir

                    if existsFile'
                        then do
                            let message =
                                     "The given path:\n"
                                  <> "\n"
                                  <> "↳ " <> dir <> "\n"
                                  <> "\n"
                                  <> "... already exists but is not a directory.\n"

                            warn message

                        else do
                            assertDirectory (FilePath.takeDirectory dir)

                            createDirectory dir

                            setPermissions dir

    cacheBaseDirectory <- getCacheBaseDirectory report

    let directory = cacheBaseDirectory </> cacheName

    let message =
             "Could not get or create the default cache directory:\n"
          <> "\n"
          <> "↳ " <> directory <> "\n"
          <> "\n"
          <> "You can enable caching by creating it if needed and setting read,\n"
          <> "write and search permissions on it or providing another cache base\n"
          <> "directory by setting the $XDG_CACHE_HOME environment variable.\n"
          <> "\n"

    assertDirectory directory <|> warn message

    return directory

getCacheBaseDirectory
    :: (MonadState CacheWarning m, Alternative m, MonadIO m) => (Text -> IO ()) -> m FilePath
getCacheBaseDirectory report = alternative₀ <|> alternative₁ <|> alternative₂
  where
    alternative₀ = do
        maybeXDGCacheHome <-
          liftIO (System.Environment.lookupEnv "XDG_CACHE_HOME")

        case maybeXDGCacheHome of
            Just xdgCacheHome -> return xdgCacheHome
            Nothing           -> empty

    alternative₁
        | isWindows = do
            maybeLocalAppDirectory <-
              liftIO (System.Environment.lookupEnv "LOCALAPPDATA")

            case maybeLocalAppDirectory of
                Just localAppDirectory -> return localAppDirectory
                Nothing                -> empty

        | otherwise = do
            maybeHomeDirectory <-
              liftIO (System.Environment.lookupEnv "HOME")

            case maybeHomeDirectory of
                Just homeDirectory -> return (homeDirectory </> ".cache")
                Nothing            -> empty

        where isWindows = System.Info.os == "mingw32"

    alternative₂ = do
        cacheWarningStatus <- State.get

        let message =
                "Could not locate a cache base directory from the environment.\n"
             <> "\n"
             <> "You can provide a cache base directory by pointing the $XDG_CACHE_HOME\n"
             <> "environment variable to a directory with read and write permissions.\n"

        case cacheWarningStatus of
            CacheNotWarned ->
                liftIO (report message)
            CacheWarned ->
                return ()

        State.put CacheWarned

        empty

-- If the URL contains headers typecheck them and replace them with their normal
-- forms.
normalizeHeadersIn :: URL -> StateT Status IO URL
normalizeHeadersIn url@URL { headers = Just headersExpression } = do
    Status { _stack } <- State.get
    -- Keep the outer load's shared-evaluation flag.  `loadWith` would turn it
    -- off, cache the header file with no body, and a later code import of
    -- that same file would then fail in `normalizeLoaded`.
    loadedExpr <- loadInlinedKeepingShared headersExpression
    let handler (e :: SomeException) = throwMissingImport (Imported _stack e)
    normalized <- liftIO $ handle handler (normalizeHeaders loadedExpr)
    return url { headers = Just (fmap absurd normalized) }

normalizeHeadersIn url = return url

-- | Empty origin headers used for remote contexts
--   (and fallback when nothing is set in env or config file)
emptyOriginHeaders :: Expr Src Import
emptyOriginHeaders = ListLit (Just (fmap absurd originHeadersTypeExpr)) mempty

-- | A fake Src to annotate headers expressions with.
--   We need to wrap headers expressions in a Note for nice error reporting,
--   and because ImportAlt handling only catches SourcedExceptions
headersSrc :: Src
headersSrc = Src {
        srcStart = SourcePos {
            sourceName = fakeSrcName,
            sourceLine = mkPos 1,
            sourceColumn = mkPos 1
        },
        srcEnd = SourcePos {
            sourceName = fakeSrcName,
            sourceLine = mkPos 1,
            sourceColumn = mkPos (Text.length fakeSrcText)
        },
        srcText = fakeSrcText
    }
  where
    fakeSrcText = "«Origin Header Configuration»"
    fakeSrcName = "[builtin]"

-- | Load headers only from the environment (used in tests)
envOriginHeaders :: Expr Src Import
envOriginHeaders = Note headersSrc (Embed (Import (ImportHashed Nothing (Env "DHALL_HEADERS")) Code))

-- | Load headers in env, falling back to config file
defaultOriginHeaders :: IO (Expr Src Import)
#ifndef WITH_HTTP
defaultOriginHeaders = return emptyOriginHeaders
#else
defaultOriginHeaders = do
    fromFile <- originHeadersFileExpr
    return (Note headersSrc (ImportAlt envOriginHeaders (Note headersSrc fromFile)))
#endif

-- | Given a headers expression, return an origin headers loader
originHeadersLoader :: IO (Expr Src Import) -> StateT Status IO OriginHeaders
originHeadersLoader headersExpr = do

    -- Load the headers using the parent stack, which should always be a local
    -- import (we only load headers for the first remote import)

    status <- State.get

    let parentStack = fromMaybe abortEmptyStack (nonEmpty (NonEmpty.tail (_stack status)))

    let headerLoadStatus = status { _stack = parentStack }

    (headers, _) <- liftIO (State.runStateT doLoad headerLoadStatus)

    -- return cached headers next time (strict to prevent space leaks)
    _ <- State.modify' (\state -> state { _loadOriginHeaders = return headers })

    return headers
  where
    abortEmptyStack = Core.internalError "Origin headers loaded with an empty stack"

    doLoad = do
        partialExpr <- liftIO headersExpr
        loaded <- loadWith (Note headersSrc (ImportAlt partialExpr emptyOriginHeaders))
        liftIO (toOriginHeaders loaded)

-- | Default starting `Status`, importing relative to the given directory.
emptyStatus :: FilePath -> Status
emptyStatus = makeEmptyStatus defaultNewManager defaultOriginHeaders

-- | See 'emptyStatus'
emptyStatusWithManager
    :: IO Manager
    -> FilePath
    -> Status
emptyStatusWithManager newManager = makeEmptyStatus newManager defaultOriginHeaders

-- | See 'emptyStatus'.
makeEmptyStatus
    :: IO Manager
    -> IO (Expr Src Import)
    -> FilePath
    -> Status
makeEmptyStatus newManager headersExpr rootDirectory =
    emptyStatusWith newManager (originHeadersLoader headersExpr) fetchRemote fetchRemoteBytes rootImport
  where
    prefix = if FilePath.isRelative rootDirectory
      then Here
      else Absolute

    pathComponents =
        fmap Text.pack (reverse (FilePath.splitDirectories rootDirectory))

    directoryAsFile = File (Directory pathComponents) "."

    rootImport = Import
      { importHashed = ImportHashed
        { hash = Nothing
        , importType = Local prefix directoryAsFile
        }
      , importMode = Code
      }

{-| Default `Status` appropriate for a server interpreting Dhall code

    Using this `Status` ensures that interpreted Dhall code cannot access
    server-local resources (like files or environment variables)
-}
remoteStatus
    :: URL
    -- ^ Public address of the server
    -> Status
remoteStatus = remoteStatusWithManager defaultNewManager

-- | See `remoteStatus`
remoteStatusWithManager :: IO Manager -> URL -> Status
remoteStatusWithManager newManager url =
    emptyStatusWith newManager (originHeadersLoader (pure emptyOriginHeaders)) fetchRemote fetchRemoteBytes rootImport
  where
    rootImport = Import
      { importHashed = ImportHashed
        { hash = Nothing
        , importType = Remote url
        }
      , importMode = Code
      }

{-| Generalized version of `load`

    You can configure the desired behavior through the initial `Status` that you
    supply.

    The result is import-free and type-checked.  Unhashed @Code@ imports are
    not necessarily β-normal ('Dhall.Import.Types.TypecheckedOnly'); hashed
    @Code@ imports are β-normal.  Callers that need a normal form (integrity
    hashes, evaluation) should normalize the result themselves.
-}
loadWith :: Expr Src Import -> StateT Status IO (Expr Src Void)
loadWith expression = do
    Status { _sharedEvaluation = saved } <- State.get
    State.modify' (\s -> s { _sharedEvaluation = False })
    fmap (\(inlined, _, _) -> unsafeCoerce inlined) (resolveImports expression)
        `finally` State.modify' (\s -> s { _sharedEvaluation = saved })

-- | Resolve imports and return only the inlined expression.
--
--   Unlike 'loadWith', this leaves '_sharedEvaluation' unchanged.  Nested
--   header loads use it so a shared outer load still records import bodies.
loadInlinedKeepingShared :: Expr Src Import -> StateT Status IO (Expr Src Void)
loadInlinedKeepingShared expression =
    fmap (\(inlined, _, _) -> unsafeCoerce inlined) (resolveImports expression)

-- | 'loadWith' for 'CollectErrors'.
--
--   Failed imports are @'Embed' ('ImportHole' n)@.  'loadWith' coerces that
--   tree to @'Expr' 'Src' 'Void'@, which is only valid when the error list is
--   empty.
loadWithHoles :: Expr Src Import -> StateT Status IO (Expr Src ImportHole)
loadWithHoles expression = do
    Status { _sharedEvaluation = saved } <- State.get
    State.modify' (\s -> s { _sharedEvaluation = False })
    fmap (\(inlined, _, _) -> inlined) (resolveImports expression)
        `finally` State.modify' (\s -> s { _sharedEvaluation = saved })

-- | Resolve imports, returning the inlined expression and a twin.
--
--   In the twin, each successfully loaded import is @'Embed' ('ImportRef' n)@.
--   The reference is stable for that import, so every use site shares one
--   thunk.  'normalizeLoaded' evaluates the twin.  'loadWith' keeps only the
--   inlined expression, which is what 'load' and @dhall resolve@ return, and
--   does not build the twin.
loadWithShared
    :: Expr Src Import -> StateT Status IO (Expr Src Void, Expr Src ImportRef)
loadWithShared expression = do
    State.modify' (\s -> s { _sharedEvaluation = True })
    fmap (\(inlined, shared, _) -> (unsafeCoerce inlined, shared)) (resolveImports expression)

-- | 'loadWithShared' for 'CollectErrors'.
--
--   The inlined expression keeps 'ImportHole's.  'loadWithShared' coerces that
--   tree to @'Expr' 'Src' 'Void'@, which is only valid when every import
--   succeeded.
loadCollectingShared
    :: Expr Src Import
    -> StateT Status IO (Expr Src ImportHole, Expr Src ImportRef)
loadCollectingShared expression = do
    State.modify' (\s -> s { _sharedEvaluation = True })
    fmap (\(inlined, shared, _) -> (inlined, shared)) (resolveImports expression)

-- | 'loadWithShared' sets '_sharedEvaluation' and then calls this.  Nested
--   loads, including the semisemantic walk of each imported file, keep the
--   flag they were entered with.  The 'Bool' is 'True' when the twin is a
--   different tree from the inlined expression.
resolveImports
    :: Expr Src Import
    -> StateT Status IO (Expr Src ImportHole, Expr Src ImportRef, Bool)
resolveImports expr₀ = case expr₀ of
  Embed import₀ -> do
    Status {..} <- State.get

    let parent = NonEmpty.head _stack

    child <- chainImport parent import₀

    let local (Chained (Import (ImportHashed _ (Remote  {})) _)) = False
        local (Chained (Import (ImportHashed _ (Local   {})) _)) = True
        local (Chained (Import (ImportHashed _ (Env     {})) _)) = True
        local (Chained (Import (ImportHashed _ (Missing {})) _)) = False

    let referentiallySane = not (local child) || local parent

    if importMode import₀ == Location || referentiallySane
        then return ()
        else throwMissingImport (Imported _stack (ReferentiallyOpaque import₀))

    if child `elem` _stack
        then throwMissingImport (Imported _stack (Cycle import₀))
        else return ()

    zoom graph . State.modify' $
        -- Add the edge `parent -> child` to the import graph (strict to prevent space leaks)
        \edges -> Depends parent child : edges

    let stackWithChild = NonEmpty.cons child _stack

    zoom stack (State.put stackWithChild)
    loaded <- loadImport child
    zoom stack (State.put _stack)
    case loaded of
        LoadHole hole -> do
            noteEmbeddedHole
            return (Embed hole, unusedTwin, True)
        LoadOk ImportSemantics { importSemantics } -> do
            let inlined = asInlined (Core.renote importSemantics)
            if _sharedEvaluation
                then do
                    ref <- ensureImportRef child
                    return (inlined, Embed ref, True)
                else return (inlined, retwin inlined, False)

{-
The code below (findImportHash) implements "opportunistic caching".

The Prelude often uses the import pattern `missing sha256:e01234af... ? p`.
This expression will be resolved by first attempting to retrieve the cached expression from the file cache if the file with the corresponding name (`1220e01234af...`) exists there.
If that fails (the file with that name is not in the file cache) then the import resolution will fall back to importing the expression `p`.

The result is that the expression `p` is imported only if the cached expression is not available.
However, the expression `p` is not hash-protected in the Dhall source code.
It will not be an error if the semantic hash of `p` does not match the hash value (`e01234af...`) specified at the missing import.
But when the actual semantic hash of `p` matches that hash value, it will not lead to errors if we cache `p` under its correct hash.
This is the "opportunistic caching".

In general, this will cache `p` when it does match the specified hash value (`e01234af...`).
This happens when a missing import is hash-protected and the failure is resolved via a non-hash-protected alternative.
The assumption is that subsequent fallback imports will often have exactly the same semantic hash as specified in a previous import.

In any expression `p ? q` the opportunistic caching rule says:

- If `p` is hash-protected and is non-cached and absent then attempt to resolve `q`.
- If `q` fails to resolve then `p ? q` also fails.
- If `q` is resolved then compute its semantic hash value.
- Look for a hash value specified in `p`; if it is found and matches the actual hash, cache the result `p` under that hash.
- The absent import `p` might itself have alternatives which are all absent; descend recursively into those and find the first hash specified, if any. This is done by `findImportHash` below.
 -}
  ImportAlt a b -> do
    Status { _insideImportAlt = wasInside } <- State.get
    State.modify' (\s -> s { _insideImportAlt = True })
    let restore =
            State.modify' (\s -> s { _insideImportAlt = wasInside })
    result <-
        (do kept <- resolveImports a
            recordResolvedAlt KeptLeftArm
            return kept
        ) `catch` handler₀ `catch` \(e :: SomeException) -> do
            restore
            throwM e
    restore
    return result
    where
      is :: forall e . Exception e => SomeException -> Bool
      is exception = Maybe.isJust (Exception.fromException @e exception)

      isNotResolutionError exception =
              is @(Imported (TypeError Src Void)) exception
          ||  is @(Imported  Cycle              ) exception
          ||  is @(Imported  HashMismatch       ) exception
          ||  is @(Imported  ParseError         ) exception

      handler₀ exception₀@(SourcedException (Src begin _ text₀) (MissingImports es₀))
          | any isNotResolutionError es₀ =
              throwM exception₀
          | otherwise = do
              (inlined, shared, copied) <- resolveImports b `catch` handler₁
              recordResolvedAlt KeptRightArm

              -- If the left side was a frozen import
              -- and the right side succeeded
              -- populate the semantic cache.
              case findImportHash a of
                Just hash
                    | exprHasHole inlined ->
                        return (inlined, shared, copied)
                    | otherwise -> do
                    Status { _reportWarning, _normalizer, _verifySemanticHash, _sharedEvaluation } <- State.get

                    -- Opportunistic cache fill normalizes the fallback.  The
                    -- language server disables hash verification and must not
                    -- pay that cost here; the @dhall@ executable still fills
                    -- the cache when verifying hashes.
                    if not _verifySemanticHash
                        then return (inlined, shared, copied)
                        else do
                            logWhen _logNF LogNF "Normalizing fallback import for semantic cache"
                            -- Delayed unhashed Code inlining can leave `inlined`
                            -- unnormalized. The semantic cache product is still the
                            -- encoded alpha-beta-normal form.  A shared load
                            -- evaluates the twin; a custom normalizer, or a load
                            -- with no twin, still walks the inlined tree.
                            normalized <-
                                case (_normalizer, _sharedEvaluation) of
                                    (Nothing, True) -> do
                                        status <- State.get
                                        liftIO
                                            ( Exception.evaluate
                                                ( Core.denote
                                                    (normalizeLoaded status shared)
                                                    :: Expr Void Void
                                                )
                                            )
                                    _ ->
                                        liftIO
                                            ( Exception.evaluate
                                                (Core.normalizeWith
                                                    _normalizer
                                                    (Core.denote (unsafeCoerce inlined :: Expr Src Void)))
                                            )

                            let bytes = encodeExpression (Core.alphaNormalize normalized)

                            let actualHash = Dhall.Crypto.sha256Hash bytes

                            if actualHash == hash
                                then do
                                    zoom cacheWarning
                                        (writeToSemanticCache _reportWarning hash bytes)

                                    -- A matching fill is the same product a semantic
                                    -- cache hit would return: the alpha-beta-normal
                                    -- form, not the delayed TypecheckedOnly fallback.
                                    let normalForm = asInlined (Core.renote normalized)
                                    return (normalForm, retwin normalForm, False)
                                else
                                    return (inlined, shared, copied)
                Nothing ->
                    return (inlined, shared, copied)
        where
          findImportHash expr = case Core.shallowDenote expr of
            Embed (Import (ImportHashed (Just hash) _) _) -> Just hash
            ImportAlt left right -> findImportHash left <|> findImportHash right
            _ -> Nothing

          handler₁ exception₁@(SourcedException (Src _ end text₁) (MissingImports es₁))
              | any isNotResolutionError es₁ =
                  throwM exception₁
              | otherwise =
                  -- Fix the source span for the error message to encompass both
                  -- alternatives, since both are equally to blame for the
                  -- failure if neither succeeds.
                  throwM (SourcedException (Src begin end text₂) (MissingImports (es₀ ++ es₁)))
            where
              text₂ = text₀ <> " ? " <> text₁

  Note a b             -> do
      let both holeExpr = return (holeExpr, unusedTwin, True)
      let finish (MissingImports es) = do
              Status { _importErrorMode, _insideImportAlt } <- State.get
              if _importErrorMode == CollectErrors && not _insideImportAlt
                  then substitutePlaceholder a b es >>= both
                  else throwM (SourcedException a (MissingImports es))

      (do
          Status { _resolvingAltSrc = savedAltSrc } <- State.get
          case Core.shallowDenote b of
              ImportAlt _ _ ->
                  State.modify' (\s -> s { _resolvingAltSrc = Just a })
              _ ->
                  return ()
          resolved <-
              resolveImports b
                  `finally` State.modify' (\s -> s { _resolvingAltSrc = savedAltSrc })
          let (inlined, shared, copied) = resolved
          let noted = Note a inlined
          return $
              if copied
                  then (noted, Note a shared, True)
                  else (noted, retwin noted, False))
          `catch` \(e :: MissingImports) -> finish e
          `catch` \(sourced@(SourcedException _ MissingImports{}) :: SourcedException MissingImports) -> do
              Status { _importErrorMode, _insideImportAlt } <- State.get
              if _importErrorMode == CollectErrors && not _insideImportAlt
                  then case sourced of
                      SourcedException _ (MissingImports es) ->
                          substitutePlaceholder a b es >>= both
                  else throwM sourced
          `catch` \EnclosingImportFailed -> do
              Status { _importErrorMode, _insideImportAlt } <- State.get
              if _importErrorMode == CollectErrors && not _insideImportAlt
                  then do
                      hole <- nextPlaceholder
                      noteEmbeddedHole
                      both (Embed hole)
                  else throwM EnclosingImportFailed
  Let binding body     -> do
      (bindingInlined, bindingShared, bindingCopied) <- pairBinding binding
      (bodyInlined, bodyShared, bodyCopied) <- resolveImports body
      let inlined = Let bindingInlined bodyInlined
      return $
          if bindingCopied || bodyCopied
              then (inlined, Let bindingShared bodyShared, True)
              else (inlined, retwin inlined, False)
  Record fields        ->
      resolveRecord Record fields
  RecordLit fields     ->
      resolveRecord RecordLit fields
  Lam cs binding body  -> do
      (bindingInlined, bindingShared, bindingCopied) <- pairFunctionBinding binding
      (bodyInlined, bodyShared, bodyCopied) <- resolveImports body
      let inlined = Lam cs bindingInlined bodyInlined
      return $
          if bindingCopied || bodyCopied
              then (inlined, Lam cs bindingShared bodyShared, True)
              else (inlined, retwin inlined, False)
  Field record selector -> do
      (recordInlined, recordShared, copied) <- resolveImports record
      let inlined = Field recordInlined selector
      return $
          if copied
              then (inlined, Field recordShared selector, True)
              else (inlined, retwin inlined, False)
  expression           -> do
      Status { _sharedEvaluation } <- State.get
      if not _sharedEvaluation
          then do
              inlined <- Syntax.unsafeSubExpressions
                  (fmap (\(child, _, _) -> child) . resolveImports)
                  expression
              return (inlined, retwin inlined, False)
          else do
              copiedRef <- liftIO (newIORef False)
              sharedChildren <- liftIO (newIORef [])
              inlined <- Syntax.unsafeSubExpressions
                  (\child -> do
                      (childInlined, childShared, childCopied) <- resolveImports child
                      liftIO $ do
                          modifyIORef' sharedChildren (childShared :)
                          when childCopied (writeIORef copiedRef True)
                      return childInlined)
                  expression
              copied <- liftIO (readIORef copiedRef)
              if not copied
                  then return (inlined, retwin inlined, False)
                  else do
                      children <- fmap reverse (liftIO (readIORef sharedChildren))
                      return (inlined, rebuildShared expression children, True)

-- | Resolve every field once.  The twin record is a new node only when a
--   field's twin differs from its inlined expression.
resolveRecord
    :: (forall a. Dhall.Map.Map Text (Syntax.RecordField Src a) -> Expr Src a)
    -> Dhall.Map.Map Text (Syntax.RecordField Src Import)
    -> StateT Status IO (Expr Src ImportHole, Expr Src ImportRef, Bool)
resolveRecord make fields = do
    pairs <- traverse pairRecordField fields
    let inlined = make (fmap (\(field, _, _) -> field) pairs)
        copied = any (\(_, _, childCopied) -> childCopied) pairs
    return $
        if copied
            then (inlined, make (fmap (\(_, field, _) -> field) pairs), True)
            else (inlined, retwin inlined, False)

pairBinding
    :: Syntax.Binding Src Import
    -> StateT Status IO (Syntax.Binding Src ImportHole, Syntax.Binding Src ImportRef, Bool)
pairBinding (Syntax.Binding src0 name src1 annotation src2 bound) = do
    annotationPair <- traverse pairAnnotation annotation
    (boundInlined, boundShared, boundCopied) <- resolveImports bound
    let inlinedAnnotation = fmap (\(annotationInlined, _, _) -> annotationInlined) annotationPair
        annotationCopied = any (\(_, _, childCopied) -> childCopied) annotationPair
        inlined =
            Syntax.Binding src0 name src1 inlinedAnnotation src2 boundInlined
    return $
        if boundCopied || annotationCopied
            then
                ( inlined
                , Syntax.Binding
                    src0
                    name
                    src1
                    (fmap (\(_, shared, _) -> shared) annotationPair)
                    src2
                    boundShared
                , True
                )
            else (inlined, retwinBinding inlined, False)
  where
    retwinBinding :: Syntax.Binding Src ImportHole -> Syntax.Binding Src ImportRef
    retwinBinding = unsafeCoerce

    pairAnnotation (src, expr) = do
        (inlined, shared, copied) <- resolveImports expr
        let noted = (src, inlined)
        return $
            if copied
                then (noted, (src, shared), True)
                else (noted, (src, retwin inlined), False)

pairRecordField
    :: Syntax.RecordField Src Import
    -> StateT Status IO
        ( Syntax.RecordField Src ImportHole
        , Syntax.RecordField Src ImportRef
        , Bool
        )
pairRecordField (Syntax.RecordField src0 expr src1 src2) = do
    (inlined, shared, copied) <- resolveImports expr
    let field = Syntax.RecordField src0 inlined src1 src2
    return $
        if copied
            then (field, Syntax.RecordField src0 shared src1 src2, True)
            else (field, retwinField field, False)
  where
    retwinField :: Syntax.RecordField Src ImportHole -> Syntax.RecordField Src ImportRef
    retwinField = unsafeCoerce

pairFunctionBinding
    :: Syntax.FunctionBinding Src Import
    -> StateT Status IO
        ( Syntax.FunctionBinding Src ImportHole
        , Syntax.FunctionBinding Src ImportRef
        , Bool
        )
pairFunctionBinding (Syntax.FunctionBinding src0 name src1 src2 annotation) = do
    (inlined, shared, copied) <- resolveImports annotation
    let binding = Syntax.FunctionBinding src0 name src1 src2 inlined
    return $
        if copied
            then (binding, Syntax.FunctionBinding src0 name src1 src2 shared, True)
            else (binding, retwinFunctionBinding binding, False)
  where
    retwinFunctionBinding
        :: Syntax.FunctionBinding Src ImportHole -> Syntax.FunctionBinding Src ImportRef
    retwinFunctionBinding = unsafeCoerce

-- | Rebuild @template@, replacing each immediate child with the next shared
--   expression.  The children were produced by the same 'unsafeSubExpressions'
--   visit order.
rebuildShared :: Expr Src Import -> [Expr Src ImportRef] -> Expr Src ImportRef
rebuildShared template sharedChildren =
    State.evalState
        (Syntax.unsafeSubExpressions (\_ -> nextShared) template)
        sharedChildren
  where
    nextShared = do
        children <- State.get
        case children of
            child : rest -> do
                State.put rest
                return child
            [] ->
                error "rebuildShared: shared expression shape does not match"

-- | Evaluate a twin from 'loadWithShared'.
--
--   Each cached import is one thunk.  Forcing the result forces an import
--   only when the result uses it, and a later use shares that thunk.  This
--   does not consult 'Status''s custom normalizer: callers that set one
--   should normalize the inlined expression instead.  An ill-kinded starting
--   context is ignored; type-checking reports that error.
normalizeLoaded :: Status -> Expr s ImportRef -> Expr t Void
normalizeLoaded status expression =
    Core.renote (dropImportRefs (quoteShared status expression))

-- | 'normalizeLoaded', or the same evaluation with quoting stopped after
--   @budget@ bytes.  'Nothing' quotes the whole normal form and the 'Bool' is
--   'False'.
normalizeLoadedCapped
    :: Maybe Int
    -> Status
    -> Expr s ImportRef
    -> (Expr t Void, Bool)
normalizeLoadedCapped Nothing status expression =
    (normalizeLoaded status expression, False)
normalizeLoadedCapped (Just nbytes) status expression =
    (Core.renote (dropImportRefs quoted), cut)
  where
    env = sharedEnvironment status
    (quoted, cut) =
        Eval.quoteBounded
            nbytes
            (Eval.envNames env)
            (Eval.eval env (Core.denote expression))

quoteShared :: Status -> Expr s ImportRef -> Expr Void ImportRef
quoteShared status expression =
    Eval.quote
        (Eval.envNames env)
        (Eval.eval env (Core.denote expression))
  where
    env = sharedEnvironment status

-- | Every 'ImportRef' resolves, so quoting leaves no 'Embed' to coerce away.
dropImportRefs :: Expr s ImportRef -> Expr s Void
dropImportRefs = unsafeCoerce

-- | Starting-context binders above the shared import thunks.
--
--   The thunks form a lazy knot: an import is evaluated the first time its
--   reference is forced, and an unused import is not evaluated.  A starting
--   context that fails to kind-check contributes no binders.
sharedEnvironment :: Status -> Eval.Environment ImportRef
sharedEnvironment Status { _startingContext, _importBodies } = env
  where
    env = case startingTypingContext _startingContext of
        Left _ ->
            Eval.Imports resolve
        Right _ ->
            foldl
                (\base (name, _) -> Eval.Skip base name)
                (Eval.Imports resolve)
                (reverse (Dhall.Context.toList _startingContext))

    bodies =
        LazyIntMap.fromList
            [ (n, body)
            | (ImportRef n, body) <- Dhall.Map.toList _importBodies
            ]

    values =
        LazyIntMap.map
            (\body -> Eval.eval env (Core.denote body))
            bodies

    resolve (ImportRef n) =
        case LazyIntMap.lookup n values of
            Just value ->
                value
            Nothing ->
                error "sharedEnvironment: shared import has no body (were import bodies dropped with '_keepImportBodies = False'?)"

-- | Resolve all imports within an expression
--
-- The result is import-free and type-checked, but not necessarily β-normal:
-- unhashed @Code@ imports may still contain @let@s and unsaturated
-- applications.  Hashed @Code@ imports are β-normal.  Use
-- 'Dhall.Core.normalize' (or @dhall normalize@) when a normal form is
-- required.
load :: Expr Src Import -> IO (Expr Src Void)
load = loadWithManager defaultNewManager

-- | See 'load'.
loadWithManager :: IO Manager -> Expr Src Import -> IO (Expr Src Void)
loadWithManager newManager =
    loadWithStatus
        (makeEmptyStatus newManager defaultOriginHeaders ".")
        UseSemanticCache

-- | Resolve all imports within an expression, importing relative to the given
-- directory.
--
-- See 'load' for the β-normalization status of the result.
loadRelativeTo :: FilePath -> SemanticCacheMode -> Expr Src Import -> IO (Expr Src Void)
loadRelativeTo parentDirectory = loadWithStatus
    (makeEmptyStatus defaultNewManager defaultOriginHeaders parentDirectory)

-- | 'loadRelativeTo', and the type of the result.
--
--   Uses 'typecheckLoaded', so a resolved import is not type-checked by
--   walking its fully inlined tree unless that check cannot be reused.
loadRelativeToAndTypecheck
    :: FilePath
    -> SemanticCacheMode
    -> Expr Src Import
    -> IO (Expr Src Void, Either (TypeError Src Void) (Expr Src Void))
loadRelativeToAndTypecheck parentDirectory mode expression = do
    let status =
            makeEmptyStatus defaultNewManager defaultOriginHeaders parentDirectory
    (resolved, status') <-
        State.runStateT
            (loadWith expression)
            status { _semanticCacheMode = mode }
    inferred <-
        State.evalStateT (typecheckLoaded expression resolved) status'
    pure (resolved, inferred)

-- | 'loadRelativeToAndTypecheck', then the normal form of the shared twin.
--
--   Callers have no custom normalizer.  The inlined expression is not
--   normalized.
loadRelativeToTypecheckAndNormalize
    :: FilePath
    -> SemanticCacheMode
    -> Expr Src Import
    -> IO (Expr Src Void, Either (TypeError Src Void) (Expr Src Void))
loadRelativeToTypecheckAndNormalize parentDirectory mode expression =
    loadRelativeToTypecheckAndNormalizeWith
        parentDirectory
        mode
        defaultLogFlags
        ""
        expression

-- | 'loadRelativeToTypecheckAndNormalize', logging the root type-check and
--   normal form under the given flags.  @source@ is the name in those lines.
--   Per-import lines still come from import resolution.
loadRelativeToTypecheckAndNormalizeWith
    :: FilePath
    -> SemanticCacheMode
    -> LogFlags
    -> Text
    -> Expr Src Import
    -> IO (Expr Src Void, Either (TypeError Src Void) (Expr Src Void))
loadRelativeToTypecheckAndNormalizeWith parentDirectory mode flags source expression = do
    let status =
            (makeEmptyStatus defaultNewManager defaultOriginHeaders parentDirectory)
                { _logFlags = flags }
    ((resolved, shared), status') <-
        State.runStateT
            (loadWithShared expression)
            status { _semanticCacheMode = mode }
    when (_logTypecheck flags) $
        _reportLog status' LogTypecheck ("Typechecking " <> source)
    inferred <-
        State.evalStateT (typecheckLoaded expression resolved) status'
    when (_logNF flags) $
        _reportLog status' LogNF ("Normalizing " <> source)
    normalized <-
        Exception.evaluate (normalizeLoaded status' shared :: Expr Src Void)
    pure (normalized, inferred)

-- | See 'loadRelativeTo'.
loadWithStatus
    :: Status
    -> SemanticCacheMode
    -> Expr Src Import
    -> IO (Expr Src Void)
loadWithStatus status semanticCacheMode expression =
    State.evalStateT
        (loadWith expression)
        status { _semanticCacheMode = semanticCacheMode }

encodeExpression :: Expr Void Void -> Data.ByteString.ByteString
encodeExpression expression = bytesStrict
  where
    intermediateExpression :: Expr Void Import
    intermediateExpression = fmap absurd expression

    encoding = Codec.Serialise.encode intermediateExpression

    bytesStrict = Write.toStrictByteString encoding

-- | Hash a fully resolved, αβ-normal expression
--
-- The argument must already be β-normalized and α-normalized.  The semantic
-- integrity check is defined as the SHA-256 of the binary encoding of that
-- αβ-normal form.  Hashing a typechecked-but-unreduced tree (for example the
-- result of 'load' of an unhashed @Code@ import) produces a value that is
-- __not__ a valid integrity hash.
hashExpression :: Expr Void Void -> Dhall.Crypto.SHA256Digest
hashExpression = Dhall.Crypto.sha256Hash . encodeExpression

{-| Convenience utility to hash a fully resolved, αβ-normal expression and
    return the base-16 encoded hash with the @sha256:@ prefix

    In other words, the output of this function can be pasted into Dhall
    source code to add an integrity check to an import.

    As with 'hashExpression', the argument must already be αβ-normal.
-}
hashExpressionToCode :: Expr Void Void -> Text
hashExpressionToCode expr =
    "sha256:" <> Text.pack (show (hashExpression expr))

-- | When an expression is only a code import, return that import.
singleCodeImport :: Expr Src Import -> Maybe Import
singleCodeImport (Note _ child) = singleCodeImport child
singleCodeImport (Embed import_) = Just import_
singleCodeImport _ = Nothing

-- | Look up cached semantics for an import resolved from the status root.
lookupCachedImportSemantics :: Status -> Import -> IO (Maybe ImportSemantics)
lookupCachedImportSemantics status@Status { _stack, _cache } import_ = do
    let parent = NonEmpty.head _stack
    (chained, _) <- State.runStateT (chainImport parent import_) status
    pure (Dhall.Map.lookup chained _cache)

-- | Produce the αβ-normal form required for 'hashExpression'.
--
--   An already-normalized import is only α-normalized.  Otherwise a custom
--   normalizer sees the inlined semantics.  The builtin normalizer evaluates
--   the shared twin, so each imported file is normalized once.  A load that
--   did not build the twin normalizes the inlined semantics.
alphaBetaNormalForIntegrityHash
    :: Status
    -> Maybe (Core.ReifiedNormalizer Void)
    -> Import
    -> ImportSemantics
    -> IO (Expr Void Void)
alphaBetaNormalForIntegrityHash _ _ _ ImportSemantics
    { importSemantics
    , importNormalizationStatus = AlreadyNormalized
    } =
        pure (Core.alphaNormalize importSemantics)
alphaBetaNormalForIntegrityHash status Nothing import_ ImportSemantics { importSemantics } = do
    logHashNF status import_
    body <- lookupSharedBody status import_
    case body of
        Just twin ->
            Exception.evaluate
                (Core.alphaNormalize (normalizeLoaded status twin))
        Nothing ->
            Exception.evaluate
                (Core.alphaNormalize (Core.normalize importSemantics))
alphaBetaNormalForIntegrityHash status customNormalizer import_ ImportSemantics { importSemantics } = do
    logHashNF status import_
    Exception.evaluate
        (Core.alphaNormalize (Core.normalizeWith customNormalizer importSemantics))

-- | Log normalization of an import that is not already in normal form.
logHashNF :: Status -> Import -> IO ()
logHashNF Status { _logFlags = LogFlags { _logNF = True }, _reportLog } import_ =
    _reportLog LogNF ("Normalizing " <> prettyImport import_)
logHashNF _ _ =
    pure ()

-- | The twin body of an import loaded with 'loadWithShared'.
lookupSharedBody :: Status -> Import -> IO (Maybe (Expr Src ImportRef))
lookupSharedBody status@Status { _stack, _importRefs, _importBodies } import_ = do
    let parent = NonEmpty.head _stack
    chained <- State.evalStateT (chainImport parent import_) status
    pure $ do
        ref <- Dhall.Map.lookup chained _importRefs
        Dhall.Map.lookup ref _importBodies

-- | A call to `assertNoImports` failed because there was at least one import
data ImportResolutionDisabled = ImportResolutionDisabled deriving (Exception)

instance Show ImportResolutionDisabled where
    show _ = "\nImport resolution is disabled"

-- | Assert than an expression is import-free
assertNoImports :: MonadIO io => Expr Src Import -> io (Expr Src Void)
assertNoImports expression =
    Core.throws (traverse (\_ -> Left ImportResolutionDisabled) expression)
{-# INLINABLE assertNoImports #-}

-- Run a StateT action on one field of the surrounding state.
--
-- Every Status lens is a single field, so reading that field, running the
-- inner action, and writing the field back matches microlens-mtl's zoom.
zoom :: Monad m => Lens' s a -> State.StateT a m r -> State.StateT s m r
zoom l action = State.StateT $ \s -> do
    (r, a) <- State.runStateT action (view l s)
    return (r, set l a s)

logWhen :: (LogFlags -> Bool) -> LogPhase -> Text -> StateT Status IO ()
logWhen selector phase message = do
    Status { _logFlags, _reportLog } <- State.get
    when (selector _logFlags) $
        liftIO (_reportLog phase message)
{-# INLINE logWhen #-}

prettyChained :: Chained -> Text
prettyChained (Chained import_) = prettyImport import_

-- | Pretty-print an import for log messages (without HTTP headers).
prettyImport :: Import -> Text
prettyImport (Import (ImportHashed hash importType) mode) =
    Core.pretty (Import (ImportHashed hash importType') mode)
  where
    importType' = case importType of
        Remote url -> Remote (url { headers = Nothing })
        Local Syntax.Absolute (File (Directory cs) name) ->
            Local Syntax.Absolute (File (Directory (stripTrailingRoot cs)) name)
        other -> other

    stripTrailingRoot [] = []
    stripTrailingRoot ["/"] = []
    stripTrailingRoot (x : xs) = x : stripTrailingRoot xs

{-| This function is used by the @--transitive@ option of the
    @dhall {freeze,format,lint}@ subcommands to determine which dependencies
    to descend into

#ifndef mingw32_HOST_OS
    >>> dependencyToFile (emptyStatus ".") Import{ importHashed = ImportHashed{ hash = Nothing, importType = Local Here (File (Directory []) "foo") }, importMode = Code }
    Just "./foo"

    >>> dependencyToFile (emptyStatus "./foo") Import{ importHashed = ImportHashed{ hash = Nothing, importType = Local Here (File (Directory []) "bar") }, importMode = Code }
    Just "./foo/bar"


    >>> dependencyToFile (emptyStatus "./foo") Import{ importHashed = ImportHashed{ hash = Nothing, importType = Remote (URL HTTPS "example.com" (File (Directory []) "") Nothing Nothing) }, importMode = Code }
    Nothing

    >>> dependencyToFile (emptyStatus ".") Import{ importHashed = ImportHashed{ hash = Nothing, importType = Env "foo" }, importMode = Code }
    Nothing
#endif
-}
dependencyToFile :: Status -> Import -> IO (Maybe FilePath)
dependencyToFile status import_ = flip State.evalStateT status $ do
    parent :| _ <- zoom stack State.get

    child <- fmap chainedImport (chainImport parent import_)

    let ignore = return Nothing

    -- We only need to transitively modify code imports since other import
    -- types are not interpreted and therefore don't need to be modified
    case importMode child of
        RawText ->
            ignore

        RawBytes ->
            ignore

        Location ->
            ignore

        Code ->
            case importType (importHashed child) of
                Local filePrefix file -> do
                    let Status{ _getHomeDirectory } = status

                    let descend = liftIO $ do
                            path <- localToPathWith _getHomeDirectory filePrefix file

                            return (Just path)

                    -- Only follow relative imports when modifying dependencies.
                    -- Carefully note that we check the file prefix of the
                    -- original import (before chaining), since the chained
                    -- import will inherit the file prefix of the parent import.
                    case importType (importHashed import_) of
                        Local Here   _ -> descend
                        Local Parent _ -> descend
                        _              -> ignore

                -- Don't transitively modify any other type of import
                Remote{} ->
                    ignore

                Missing ->
                    ignore

                Env{} ->
                    ignore
