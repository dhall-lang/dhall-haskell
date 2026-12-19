{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE RecordWildCards     #-}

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
    , loadRelativeToTypecheckAndNormalizeWithMode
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

import Control.DeepSeq            (force)
import Control.Monad              (when)
import Control.Monad.IO.Class     (MonadIO (..))
import qualified Data.List.NonEmpty               as NonEmpty
import Data.Text                  (Text)
import Data.Void                  (Void)
import Dhall.Import.Cache
    ( decodeSemanticCache
    , hashExpression
    , hashExpressionToCode
    , writeExpressionToSemanticCache
    )
import Dhall.Import.Chain
    ( chainImport
    , chainedChangeMode
    , chainedFromLocalHere
    , localToPath
    )
import Dhall.Import.Check
    ( typecheckLoaded
    , typecheckLoadedBounded
    , typecheckParsedInContext
    , typecheckWithAlreadyCheckedImports
    , typecheckWithAlreadyCheckedImportsBounded
    )
import Dhall.Import.Errors
    ( Cycle (..)
    , HashMismatch (..)
    , ImportResolutionDisabled (..)
    , Imported (..)
    , MissingEnvironmentVariable (..)
    , MissingFile (..)
    , MissingImports (..)
    , ReferentiallyOpaque (..)
    , RemoteImportsDisabled (..)
    , plainShowImportError
    )
import Dhall.Import.Headers       (toHeaders)
import Dhall.Import.Fetch
    ( defaultOriginHeaders
    , emptyOriginHeaders
    , envOriginHeaders
    , fetchRemote
    , fetchRemoteBytes
    )
import Dhall.Import.Resolve
    ( dependencyToFile
    , loadCollectingShared
    , loadWith
    , loadWithHoles
    , loadWithShared
    , normalizeHeadersIn
    , originHeadersLoader
    , resolveImports
    )
import Dhall.Import.Shared
    ( normalizeLoaded
    , normalizeLoadedCapped
    )
import Dhall.Import.Types
    ( CacheWarning (..)
    , Chained (..)
    , CollectedImportError (..)
    , Depends (..)
    , HTTPHeader
    , ImportErrorMode (..)
    , ImportHole (..)
    , ImportRef (..)
    , ImportSemantics (..)
    , KnownImportType (..)
    , LogFlags (..)
    , Manager
    , NormalizationStatus (..)
    , PrettyHttpException (..)
    , RemoteImportMode (..)
    , ResolvedImportSource (..)
    , SemanticCacheMode (..)
    , Status (..)
    , cache
    , collectedImportErrors
    , defaultLogFlags
    , defaultNewManager
    , emptyStatusWith
    , graph
    , importEdgeHash
    , importErrorMode
    , importNormalizationStatus
    , importSemantics
    , importSources
    , importTypes
    , logFlags
    , merkleHashCache
    , normalizer
    , parserImplementation
    , prettyImport
    , remote
    , remoteBytes
    , remoteImportMode
    , reportLog
    , reportWarning
    , resolvedSubstitutions
    , stack
    , startingContext
    , substitutions
    , verifySemanticHash
    )
import Dhall.Parser
    ( ParserImplementation (..)
    , Src
    )
import Dhall.Syntax
    ( Directory (..)
    , Expr (..)
    , File (..)
    , FilePrefix (..)
    , Import (..)
    , ImportHashed (..)
    , ImportMode (..)
    , ImportType (..)
    , URL
    )
import Dhall.TypeCheck            (TypeError)
import Dhall.Util                 (LogPhase (..))

import qualified Control.Exception                as Exception
import qualified Control.Monad.State.Strict       as State
import qualified Data.Text                        as Text
import qualified Dhall.Core                       as Core
import qualified Dhall.Map
import qualified System.FilePath                  as FilePath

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

-- | Install the loader hooks that 'emptyStatusWith' leaves as errors.
--
--   Those fields exist so chaining and loading can live in separate
--   modules.  Every public constructor goes through this helper.
installLoaderHooks :: Status -> Status
installLoaderHooks status =
    status
        { _normalizeHeadersIn = normalizeHeadersIn
        , _resolveImports = resolveImports
        }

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
    installLoaderHooks
        (emptyStatusWith newManager (originHeadersLoader headersExpr) fetchRemote fetchRemoteBytes rootImport)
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
    installLoaderHooks
        (emptyStatusWith newManager (originHeadersLoader (pure emptyOriginHeaders)) fetchRemote fetchRemoteBytes rootImport)
  where
    rootImport = Import
      { importHashed = ImportHashed
        { hash = Nothing
        , importType = Remote url
        }
      , importMode = Code
      }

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
loadRelativeToTypecheckAndNormalizeWith parentDirectory mode flags source expression =
    loadRelativeToTypecheckAndNormalizeWithMode
        parentDirectory
        mode
        AllowRemoteImports
        flags
        source
        expression

-- | 'loadRelativeToTypecheckAndNormalizeWith', choosing whether URL imports
--   may fetch.  The returned expression is forced to normal form.
loadRelativeToTypecheckAndNormalizeWithMode
    :: FilePath
    -> SemanticCacheMode
    -> RemoteImportMode
    -> LogFlags
    -> Text
    -> Expr Src Import
    -> IO (Expr Src Void, Either (TypeError Src Void) (Expr Src Void))
loadRelativeToTypecheckAndNormalizeWithMode parentDirectory mode remoteMode flags source expression = do
    let status =
            (makeEmptyStatus defaultNewManager defaultOriginHeaders parentDirectory)
                { _logFlags = flags
                , _semanticCacheMode = mode
                , _remoteImportMode = remoteMode
                }
    ((resolved, shared), status') <-
        State.runStateT (loadWithShared expression) status
    when (_logTypecheck flags) $
        _reportLog status' LogTypecheck ("Typechecking " <> source)
    inferred <-
        State.evalStateT (typecheckLoaded expression resolved) status'
    when (_logNF flags) $
        _reportLog status' LogNF ("Normalizing " <> source)
    normalized <-
        Exception.evaluate
            (force (normalizeLoaded status' shared :: Expr Src Void))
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

-- | Assert than an expression is import-free
assertNoImports :: MonadIO io => Expr Src Import -> io (Expr Src Void)
assertNoImports expression =
    Core.throws (traverse (\_ -> Left ImportResolutionDisabled) expression)
{-# INLINABLE assertNoImports #-}

