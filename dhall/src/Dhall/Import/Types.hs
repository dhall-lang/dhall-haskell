{-# LANGUAGE CPP               #-}
{-# LANGUAGE NamedFieldPuns    #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes        #-}
{-# LANGUAGE RecordWildCards   #-}

{-# OPTIONS_GHC -Wall #-}

module Dhall.Import.Types where

import Control.Exception                (Exception, SomeException)
import Control.Monad                    (when)
import Control.Monad.IO.Class           (MonadIO (..))
import Control.Monad.Trans.State.Strict (StateT)
import Data.ByteString                  (ByteString)
import Data.CaseInsensitive             (CI)
import Data.Dynamic
import Data.HashMap.Strict              (HashMap)
import Data.List.NonEmpty               (NonEmpty)
import Data.Text                        (Text)
import Data.Void                        (Void)
import Dhall.Context                    (Context)
import Dhall.Core
    ( Expr
    , Import (..)
    , ImportHashed (..)
    , ImportType (..)
    , ReifiedNormalizer (..)
    , URL (..)
    )
import Dhall.Syntax
    ( Directory (..)
    , File (..)
    )
import Dhall.Crypto                     (SHA256Digest)
import Dhall.Map                        (Map)
import Dhall.Parser                     (ParserImplementation (HappyParser), Src)
import Dhall.Util                       (LogPhase (..))
import Lens.Micro                       (Lens', lens, set)
import Lens.Micro.Extras                (view)
import Prettyprinter                    (Pretty (..))

#ifdef WITH_HTTP
import qualified Dhall.Import.Manager
#endif

import qualified Control.Monad.Trans.State.Strict as State
import qualified Dhall.Context
import qualified Dhall.Core         as Core
import qualified Dhall.Map          as Map
import qualified Dhall.Substitution
import qualified Dhall.Syntax       as Syntax
import qualified Dhall.Util
import qualified System.Directory   as Directory

-- | Key of one loaded import in the shared evaluation environment.
--
--   The twin expression uses @'Embed' ('ImportRef' n)@ at each use site.
--   'Dhall.Import.normalizeLoaded' resolves every reference to one thunk.
newtype ImportRef = ImportRef Int
    deriving (Eq, Ord, Show)

-- | A failed import in a collected expression.
--
--   The inlined tree holds @'Embed' ('ImportHole' n)@.  The source span, the
--   import, and the errors live on 'CollectedImportError', not in a variable
--   name.
newtype ImportHole = ImportHole Int
    deriving (Eq, Ord, Show)

-- | A fully \"chained\" import, i.e. if it contains a relative path that path
--   is relative to the current directory. If it is a remote import with headers
--   those are well-typed (either of type `List { header : Text, value Text}` or
--   `List { mapKey : Text, mapValue Text})` and in normal form. These
--   invariants are preserved by the API exposed by @Dhall.Import@.
newtype Chained = Chained
    { chainedImport :: Import
      -- ^ The underlying import
    }
  deriving (Eq, Ord)

instance Pretty Chained where
    pretty (Chained import_) = pretty import_

-- | Which side of @?@ resolution kept.
data ResolvedAltArm
    = KeptLeftArm
    | KeptRightArm
    deriving (Eq, Show)

-- | Identity of a @?@ whose kept arm was recorded.
--
--   Parsed source wraps @?@ in a 'Src' note.  An API-built tree may omit
--   that note, so the alternative is also keyed by its path from the root
--   of the file.  The path stays the same when root substitutions rewrite
--   the alternative's syntax, and it distinguishes two copies of the same
--   unnoted @?@.  The syntax itself remains a fallback key.
--   A source span plus path distinguishes two alternatives that share a
--   dummy span, while a detached fragment can still fall back to the span.
data ResolvedAltKey
    = ResolvedAltSrc Src
    | ResolvedAltSrcPath Src [Int]
    | ResolvedAltPath [Int]
    | ResolvedAltExpr (Expr Src Import)
    deriving (Eq, Ord)

-- | Extend a @?@ path by one child index.
--
--   The head is the innermost index.  Resolution records this path while
--   walking a file, and type-checking reconstructs the same path from the
--   parsed tree.  A 'Note' is transparent and does not add an index.
extendAltPath :: Int -> [Int] -> [Int]
extendAltPath index path = index : path

-- | Whether an imported expression has already been beta-normalized.
data NormalizationStatus
    = AlreadyNormalized
    -- ^ The expression is typechecked and beta-normal.
    | TypecheckedOnly
    -- ^ The expression is import-free and typechecked, but not necessarily
    --   beta-normal.

-- | An import that has been fully interpreted
data ImportSemantics = ImportSemantics
    { importSemantics :: Expr Void Void
    -- ^ The import-free expression returned after loading and resolving all
    --   remaining transitive imports.

    , importNormalizationStatus :: NormalizationStatus
    -- ^ Whether 'importSemantics' has already been beta-normalized.

    , importEdgeHash :: Maybe SHA256Digest
    -- ^ Hash this import contributes to a parent's disk-cache key, when one
    --   was computed.  A memory-cache hit restores this into
    --   '_merkleHashCache'.  A verified frozen import stores its integrity
    --   hash.  An unverified source load stores the source-derived merkle
    --   hash.  When the kept @?@ arm is unknown, the hash names the loaded
    --   product.
    }

-- | `parent` imports (i.e. depends on) `child`
data Depends = Depends { parent :: Chained, child :: Chained }

{-| This enables or disables the semantic cache for imports protected by
    integrity checks.

    'IgnoreSemanticCache' skips reads of hash-protected products in @dhall/@.
    Semisemantic reads and writes for ordinary Code imports still occur, as
    do writes of newly verified semantic-cache entries. It is not a fully
    cache-free mode.
-}
data SemanticCacheMode = IgnoreSemanticCache | UseSemanticCache deriving (Eq)

{-| Whether URL imports may fetch.

    'AllowRemoteImports' is the default.  'RejectRemoteImports' fails an
    @http@ or @https@ import used as code, @as Text@, or @as Bytes@ before
    either import cache is consulted and before headers are resolved.
    @as Location@, local files, and @env:@ imports are unchanged, including
    @as Text@ and @as Bytes@.

    This is not the Cabal flag @-f-with-http@.  Nixpkgs compiles @dhall@ with
    that flag disabled so the binary has no HTTP client.  A hashed URL import
    still resolves when Nix has already placed it in the semantic cache; a
    cache miss fails inside Dhall instead of opening a connection.
    'RejectRemoteImports' still links the HTTP client, and it rejects those
    cache hits.  @as Location@ fetches nothing under either control.
-}
data RemoteImportMode = AllowRemoteImports | RejectRemoteImports
    deriving (Eq, Show)

-- | Shared state for HTTP requests
type Manager =
#ifdef WITH_HTTP
    Dhall.Import.Manager.Manager
#else
    ()
#endif

-- | The default HTTP 'Manager'
defaultNewManager :: IO Manager
defaultNewManager =
#ifdef WITH_HTTP
  Dhall.Import.Manager.defaultNewManager
#else
  pure ()
#endif

-- | HTTP headers
type HTTPHeader = (CI ByteString, ByteString)

-- | A map of site origin -> HTTP headers
type OriginHeaders = HashMap Text [HTTPHeader]

{-| Used internally to track whether or not we've already warned the user about
    caching issues
-}
data CacheWarning = CacheNotWarned | CacheWarned

-- | Which phases emit progress messages during import resolution,
--   type-checking, and normalization.
data LogFlags = LogFlags
    { _logImport :: !Bool
    -- ^ Log import resolution progress
    , _logTypecheck :: !Bool
    -- ^ Log type-checking progress
    , _logNF :: !Bool
    -- ^ Log normalization progress
    } deriving (Eq, Show)

-- | Default 'LogFlags': all logging disabled.
defaultLogFlags :: LogFlags
defaultLogFlags = LogFlags
    { _logImport = False
    , _logTypecheck = False
    , _logNF = False
    }

-- | State threaded throughout the import process
data Status = Status
    { _stack :: NonEmpty Chained
    -- ^ Stack of `Import`s that we've imported along the way to get to the
    -- current point

    , _graph :: [Depends]
    -- ^ Graph of all the imports visited so far, represented by a list of
    --   import dependencies.

    , _cache :: Map Chained ImportSemantics
    -- ^ Cache of imported expressions with their node id in order to avoid
    --   importing the same expression twice with different values

    , _importTypes :: Map Chained (Expr Src Void)
    -- ^ Type of each cached import, recorded when that import is type-checked
    --   so a parent can reuse it instead of inferring the child again.

    , _importRefs :: Map Chained ImportRef
    -- ^ Stable reference of each cached import in the shared evaluation
    --   environment.  Allocated once, the first time that import is loaded.

    , _importBodies :: Map ImportRef (Expr Src ImportRef)
    -- ^ Body of each cached import with child imports replaced by their
    --   references.  Source spans are stripped when the body is stored.
    --   An already-closed import stores that closed expression.

    , _importRefCount :: !Int
    -- ^ Next 'ImportRef' to allocate.

    , _merkleHashCache :: Map Chained SHA256Digest
    -- ^ Per-run map from import to the hash used as that import's contribution
    --   to a parent's disk-cache key. Code imports without an integrity hash
    --   store the hash of their own syntax; @as Text@ / @as Bytes@ /
    --   @as Location@ store a mode-qualified hash of their contents. A
    --   source load of a frozen import stores the source-derived merkle
    --   hash when hash verification is off. A verified frozen load,
    --   including a semantic-cache hit, stores the declared integrity
    --   hash. When the kept @?@ arm is unknown, the entry stores a hash
    --   of the loaded product. Caching these avoids encoding a child's
    --   full normal form just to name the parent cache entry.

    , _importChainAliases :: Map Chained Chained
    -- ^ Header-normalized identity of a remote import, keyed by the
    --   identity before headers were normalized.  A quiet @?@ fallback
    --   looks up this map so it can test cache membership without
    --   evaluating headers.

    , _merkleContextFingerprint :: Maybe SHA256Digest
    -- ^ Cached hash of '_startingContext' for merkle keys. 'Nothing' until
    --   the first unhashed Code import. Cleared when the context is replaced.

    , _merkleSubstitutionsFingerprint :: Maybe SHA256Digest
    -- ^ Cached hash of '_substitutions' for merkle keys. Avoids CBOR-encoding
    --   a large substitution map once per Code import. Cleared when
    --   '_substitutions' is replaced.

    , _newManager :: IO Manager
    -- ^ How to obtain an HTTP 'Manager'. This is an @IO@ action, not the
    --   manager itself: initially it *creates* a manager (see
    --   'defaultNewManager'); after the first successful HTTP request that
    --   action is replaced with @'pure' manager@ so later requests reuse
    --   the same manager.

    , _loadOriginHeaders :: StateT Status IO OriginHeaders
    -- ^ Load the origin headers from environment or configuration file.
    --   After loading once, further evaluations return the cached version.

    , _remote :: URL -> StateT Status IO Text
    -- ^ The remote resolver, fetches the content at the given URL.

    , _remoteBytes :: URL -> StateT Status IO Data.ByteString.ByteString
    -- ^ Like `_remote`, except for `Dhall.Syntax.Expr.Bytes`

    , _normalizeHeadersIn :: URL -> StateT Status IO URL
    -- ^ Type-check URL headers and replace them with their normal forms.
    --   'Dhall.Import.emptyStatus' installs the real function so chaining
    --   can live apart from the loader.  The default from 'emptyStatusWith'
    --   calls 'Dhall.Core.internalError'.  Start from 'emptyStatus' rather
    --   than building 'Status' by hand.

    , _resolveImports
        :: Expr Src Import
        -> StateT Status IO (Expr Src ImportHole, Expr Src ImportRef, Bool)
    -- ^ Walk a parsed file and replace each import.  Installed together
    --   with '_normalizeHeadersIn'.  The default from 'emptyStatusWith'
    --   calls 'Dhall.Core.internalError'.

    , _substitutions :: Dhall.Substitution.Substitutions Src Void

    , _resolvedSubstitutions
        :: Maybe (Dhall.Substitution.ResolvedSubstitutions Src Void)
    -- ^ Cached result of 'Dhall.Substitution.resolveSubstitutions' for
    --   '_substitutions'. The raw map does not change during a run (only
    --   per-binder copies while walking an AST), so this is computed at most
    --   once. 'Nothing' until the first import-path substitute. Cleared when
    --   '_substitutions' is replaced.

    , _normalizer :: Maybe (ReifiedNormalizer Void)

    , _startingContext :: Context (Expr Src Void)

    , _semanticCacheMode :: SemanticCacheMode

    , _remoteImportMode :: RemoteImportMode
    -- ^ 'RejectRemoteImports' fails URL imports that would fetch.  See
    --   'RemoteImportMode'.  The default, from 'emptyStatusWith', is
    --   'AllowRemoteImports'.

    , _cacheWarning :: CacheWarning
    -- ^ Records whether or not we already warned the user about issues with
    --   cache directory

    , _reportWarning :: Text -> IO ()
    -- ^ Action to report warnings with (defaults to writing to stderr)

    , _logFlags :: LogFlags
    -- ^ Which phases emit progress messages (defaults to 'defaultLogFlags')

    , _parserImplementation :: ParserImplementation
    -- ^ Parser used for imported source.  Defaults to 'HappyParser'.
    --   'MegaparsecParser' skips the Alex lexer and Happy parser.

    , _reportLog :: Dhall.Util.LogPhase -> Text -> IO ()
    -- ^ Action to report progress log messages with (defaults to writing to stderr)

    , _getHomeDirectory :: IO FilePath
    -- ^ Action to get the home directory for resolving @~@ imports (special case for Windows tests)

    , _importErrorMode :: ImportErrorMode
    -- ^ 'FailFast' (the default used by 'Dhall.Import.load') throws on the
    --   first import error.  'CollectErrors' records every failure and
    --   continues.  @?@ alternatives stay fail-fast either way.

    , _insideImportAlt :: Bool
    -- ^ 'True' while resolving either side of @?@.  Failures there must
    --   throw so the other side can run.

    , _collectedImportErrors :: [CollectedImportError]
    -- ^ Import failures recorded in 'CollectErrors' mode, innermost first.

    , _placeholderCount :: !Int
    -- ^ Next 'ImportHole' index.

    , _embeddedHoleCount :: !Int
    -- ^ How many holes have been placed into a resolved expression.  A file
    --   compares this before and after resolving its imports, instead of
    --   walking the inlined tree to look for a hole.

    , _importHoles :: Map Chained ImportHole
    -- ^ Imports that failed and were replaced by a hole.  They are not values
    --   in '_cache'.

    , _importSources :: Map Chained ResolvedImportSource
    -- ^ Text and location captured when an import was actually fetched.

    , _keepImportSources :: Bool
    -- ^ 'False' when no caller reads '_importSources'.  It then stays empty
    --   instead of holding the source text of every fetched file.

    , _keepImportBodies :: Bool
    -- ^ 'False' on a private path that neither returns 'Status' nor evaluates
    --   the shared expression.  'Dhall.resolveSharedWithSettings' leaves this
    --   'True', including when a custom normalizer is set, so
    --   'normalizeLoaded' can still run.  '_importBodies' then stays empty
    --   only for callers that would not read it.

    , _sharedEvaluation :: Bool
    -- ^ 'True' when the current traversal is building a twin.
    --   'loadWith' leaves this 'False' and does not build a second syntax
    --   tree.  After 'loadWithShared' returns, this flag is restored, but
    --   retained bodies can still be evaluated with 'normalizeLoaded'.

    , _verifySemanticHash :: Bool
    -- ^ When 'True', a hashed import is normalized and rejected if its
    --   semantic hash differs.  The language server leaves this 'False'
    --   during ordinary loads and checks a hash only when asked.

    , _keepVerifiedSource :: Bool
    -- ^ When 'True', a verified hashed miss on the shared evaluation path
    --   keeps the resolved source as 'TypecheckedOnly'.  The cache still
    --   stores the αβ-normal CBOR.  The default is 'False', so 'load',
    --   'loadWithShared', and callers that return the resolved tree still
    --   inline the β-normal form.

    , _resolvedAlts :: Map (Chained, ResolvedAltKey) ResolvedAltArm
    -- ^ Arm of @?@ that resolution kept, keyed by the file that contains the
    --   alternative and that alternative's path, source span, or syntax.
    --   Type-checking looks up the path first.

    , _resolvingAltSrc :: Maybe Src
    -- ^ Span of the @?@ currently being resolved, if that alternative was
    --   wrapped in a 'Note'.  Nested alternatives save and restore this.

    , _resolvingAltExpr :: Maybe (Expr Src Import)
    -- ^ Syntax of the @?@ currently being resolved.  Nested alternatives
    --   save and restore this so an unnoted alternative can still record
    --   the arm that loaded.

    , _altPath :: [Int]
    -- ^ Path of the expression currently being resolved, as child indices
    --   from the current node toward the root of the file.  The head is the
    --   innermost index.  A 'Note' is transparent.  Nested file loads and
    --   header loads reset this to @[]@.

    , _trackAltPath :: Bool
    -- ^ 'True' while resolving a tree that contains @?@.  Path updates are
    --   skipped when the current file has no alternative, because no arm
    --   record will be written.  Nested file loads and header loads set this
    --   from the tree they are about to resolve.

    , _keptNormalizedFill :: Bool
    -- ^ 'True' when a matching @missing sha256:… ? fallback@ fill replaced
    --   this file's inlined tree with the beta-normal form.  Grafting the
    --   parsed fallback would restore the delayed child.  Nested file loads
    --   and header loads save and restore this flag.

    , _attemptedImports :: [Chained]
    -- ^ Local imports resolution tried, including a failed left arm of @?@
    --   whose graph edge was not kept.  Creating that file later can change
    --   the result.

    , _rootImportSrc :: Maybe Src
    -- ^ Span of the import in the root file currently being followed.
    }

{- Reusing 'Status' fields across loads

    '_cache', '_importTypes', '_importRefs', '_importBodies',
    '_merkleHashCache', '_resolvedAlts', and '_importChainAliases' may be
    reused when the same files are loaded again with the same
    '_startingContext', '_substitutions', '_remoteImportMode',
    '_verifySemanticHash', and '_semanticCacheMode'.

    Changing '_startingContext' through the lens clears '_importTypes'
    and '_merkleHashCache', and drops stored edge hashes from '_cache'.
    Cached values stay, because they do not depend on the starting
    context. A parent rebuilt from those values names each child by the
    loaded product until a fresh edge hash is stored. Changing
    '_substitutions' through the lens also clears '_cache' and the other
    loaded-import maps, because cached values already have substitutions
    applied. Disk keys include the matching fingerprints.

    '_verifySemanticHash', '_remoteImportMode', and '_semanticCacheMode'
    change which product is loaded. Setting any of those lenses to a
    different value clears the loaded import maps.

    When '_verifySemanticHash' is 'False', a hashed import is a source
    product. Reusing '_cache' after that file changes returns the old
    source. Drop the hashed entry, and every parent that depends on it,
    when the file changes.

    'Status' is an exported record, so a record update of those fields
    still compiles and does not clear the maps. Reuse a loaded 'Status'
    through the lenses. Changing '_verifySemanticHash',
    '_remoteImportMode', '_semanticCacheMode', '_startingContext', or
    '_substitutions' by record update leaves stale products in place.

    '_semanticCacheMode' skips hash-protected disk reads when it is
    'IgnoreSemanticCache'. Semisemantic reads and cache writes still occur.
-}

-- | Allocate the next hole index for a failed import.
--
--   Lives here so loading and resolution can share it without a module cycle.
nextPlaceholder :: StateT Status IO ImportHole
nextPlaceholder = do
    Status { _placeholderCount } <- State.get
    State.modify' $ \s -> s { _placeholderCount = _placeholderCount + 1 }
    return (ImportHole _placeholderCount)

-- | How 'Dhall.Import.loadWith' treats a failed import.
data ImportErrorMode
    = FailFast
    -- ^ Throw on the first failure.  This is what 'Dhall.Import.load' uses.
    | CollectErrors
    -- ^ Record the failure and keep resolving later imports.
    deriving (Eq, Show)

-- | A type that is known even when the import failed to resolve.
data KnownImportType = KnownText | KnownBytes | KnownLocation
    deriving (Eq, Show)

-- | One import that failed while resolving in 'CollectErrors' mode.
data CollectedImportError = CollectedImportError
    { collectedSrc :: Src
    , collectedImport :: Maybe Import
    , collectedStack :: NonEmpty Chained
    , collectedErrors :: [SomeException]
    , collectedKnownType :: Maybe KnownImportType
    , collectedHole :: ImportHole
    -- ^ Hole substituted for this failure.
    , collectedRootSrc :: Maybe Src
    -- ^ Span of the import in the root file that led to this failure.
    --   'Nothing' when the failure is in the root file itself.
    }

-- | Source text fetched for an import, and where it was fetched from.
--
--   'resolvedSourceText' is 'Nothing' for a semantic-cache hit: the original
--   source was not downloaded.  Decode the cache entry separately.
data ResolvedImportSource = ResolvedImportSource
    { resolvedSourceText :: Maybe Text
    , resolvedLocation :: Text
    }

-- | Initial `Status`, parameterised over the HTTP 'Manager',
--   the origin headers and the remote resolver,
--   importing relative to the given root import.
--
--   '_normalizeHeadersIn' and '_resolveImports' default to thunks that
--   call 'Dhall.Core.internalError'.  'Dhall.Import.emptyStatus' and
--   'Dhall.Import.remoteStatus' install the real functions.  A 'Status'
--   built only from this function cannot load imports.
emptyStatusWith
    :: IO Manager
    -> StateT Status IO OriginHeaders
    -> (URL -> StateT Status IO Text)
    -> (URL -> StateT Status IO Data.ByteString.ByteString)
    -> Import
    -> Status
emptyStatusWith _newManager _loadOriginHeaders _remote _remoteBytes rootImport = Status {..}
  where
    _stack = pure (Chained rootImport)

    _graph = []

    _cache = Map.empty

    _importTypes = Map.empty

    _importRefs = Map.empty

    _importBodies = Map.empty

    _importRefCount = 0

    _merkleHashCache = Map.empty

    _importChainAliases = Map.empty

    _merkleContextFingerprint = Nothing

    _merkleSubstitutionsFingerprint = Nothing

    _substitutions = Dhall.Substitution.empty

    _resolvedSubstitutions = Nothing

    _normalizer = Nothing

    _startingContext = Dhall.Context.empty

    _semanticCacheMode = UseSemanticCache

    _normalizeHeadersIn = \_ ->
        Core.internalError "Dhall.Import.Chain: header normalizer was not installed"

    _resolveImports = \_ ->
        Core.internalError "Dhall.Import.Load: import resolver was not installed"

    _remoteImportMode = AllowRemoteImports

    _cacheWarning = CacheNotWarned

    _reportWarning = Dhall.Util.printWarning

    _logFlags = defaultLogFlags

    _parserImplementation = HappyParser

    _reportLog = Dhall.Util.printLog

    _getHomeDirectory = Directory.getHomeDirectory

    _importErrorMode = FailFast

    _insideImportAlt = False

    _collectedImportErrors = []

    _placeholderCount = 0

    _embeddedHoleCount = 0

    _importHoles = Map.empty

    _importSources = Map.empty

    _keepImportSources = True

    _keepImportBodies = True

    _sharedEvaluation = False

    _verifySemanticHash = True

    _keepVerifiedSource = False

    _resolvedAlts = Map.empty

    _resolvingAltSrc = Nothing

    _resolvingAltExpr = Nothing

    _altPath = []

    _trackAltPath = True

    _keptNormalizedFill = False

    _attemptedImports = []

    _rootImportSrc = Nothing

-- | Lens from a `Status` to its `_stack` field
stack :: Lens' Status (NonEmpty Chained)
stack = lens _stack (\s x -> s { _stack = x })

-- | Lens from a `Status` to its `_graph` field
graph :: Lens' Status [Depends]
graph = lens _graph (\s x -> s { _graph = x })

-- | Lens from a `Status` to its `_cache` field
cache :: Lens' Status (Map Chained ImportSemantics)
cache = lens _cache (\s x -> s { _cache = x })

-- | Lens from a `Status` to its `_importTypes` field
importTypes :: Lens' Status (Map Chained (Expr Src Void))
importTypes = lens _importTypes (\s x -> s { _importTypes = x })

-- | Lens from a `Status` to its `_importRefs` field
importRefs :: Lens' Status (Map Chained ImportRef)
importRefs = lens _importRefs (\s x -> s { _importRefs = x })

-- | Lens from a `Status` to its `_importBodies` field
importBodies :: Lens' Status (Map ImportRef (Expr Src ImportRef))
importBodies = lens _importBodies (\s x -> s { _importBodies = x })

-- | Lens from a `Status` to its `_merkleHashCache` field
merkleHashCache :: Lens' Status (Map Chained SHA256Digest)
merkleHashCache = lens _merkleHashCache (\s x -> s { _merkleHashCache = x })

-- | Lens from a `Status` to its `_importChainAliases` field
importChainAliases :: Lens' Status (Map Chained Chained)
importChainAliases =
    lens _importChainAliases (\s x -> s { _importChainAliases = x })

-- | Lens from a `Status` to its `_remote` field
remote :: Lens' Status (URL -> StateT Status IO Text)
remote = lens _remote (\s x -> s { _remote = x })

-- | Lens from a `Status` to its `_remote` field
remoteBytes :: Lens' Status (URL -> StateT Status IO Data.ByteString.ByteString)
remoteBytes = lens _remoteBytes (\s x -> s { _remoteBytes = x })

-- | Lens from a `Status` to its `_substitutions` field
substitutions :: Lens' Status (Dhall.Substitution.Substitutions Src Void)
substitutions =
    lens
        _substitutions
        (\s x ->
            if x == _substitutions s
                then s
                else
                    (forgetLoadedProducts s)
                        { _substitutions = x
                        , _resolvedSubstitutions = Nothing
                        , _merkleSubstitutionsFingerprint = Nothing
                        }
        )

-- | Lens from a `Status` to its cached resolved substitution map
resolvedSubstitutions
    :: Lens' Status (Maybe (Dhall.Substitution.ResolvedSubstitutions Src Void))
resolvedSubstitutions =
    lens _resolvedSubstitutions (\s x -> s { _resolvedSubstitutions = x })

-- | Lens from a `Status` to its `_normalizer` field
normalizer :: Lens' Status (Maybe (ReifiedNormalizer Void))
normalizer = lens _normalizer (\s x -> s {_normalizer = x})

-- | Lens from a `Status` to its `_startingContext` field
startingContext :: Lens' Status (Context (Expr Src Void))
startingContext =
    lens
        _startingContext
        (\s x ->
            if Dhall.Context.toList x == Dhall.Context.toList (_startingContext s)
                then s
                else
                    s
                        { _startingContext = x
                        , _merkleContextFingerprint = Nothing
                        , _importTypes = Map.empty
                        , _merkleHashCache = Map.empty
                        , _cache =
                            fmap
                                (\sem -> sem { importEdgeHash = Nothing })
                                (_cache s)
                        }
        )

-- | Lens from a `Status` to its `_cacheWarning` field
cacheWarning :: Lens' Status CacheWarning
cacheWarning = lens _cacheWarning (\s x -> s { _cacheWarning = x })

-- | Lens from a `Status` to its `_reportWarning` field
reportWarning :: Lens' Status (Text -> IO ())
reportWarning = lens _reportWarning (\s x -> s { _reportWarning = x })

-- | Lens from a `Status` to its `_logFlags` field
logFlags :: Lens' Status LogFlags
logFlags = lens _logFlags (\s x -> s { _logFlags = x })

-- | Lens from a `Status` to its `_parserImplementation` field
parserImplementation :: Lens' Status ParserImplementation
parserImplementation =
    lens _parserImplementation (\s x -> s { _parserImplementation = x })

-- | Lens from a `Status` to its `_reportLog` field
reportLog :: Lens' Status (Dhall.Util.LogPhase -> Text -> IO ())
reportLog = lens _reportLog (\s x -> s { _reportLog = x })

-- | Lens from a `Status` to its `_importErrorMode` field
importErrorMode :: Lens' Status ImportErrorMode
importErrorMode = lens _importErrorMode (\s x -> s { _importErrorMode = x })

-- | Lens from a `Status` to its `_collectedImportErrors` field
collectedImportErrors :: Lens' Status [CollectedImportError]
collectedImportErrors =
    lens _collectedImportErrors (\s x -> s { _collectedImportErrors = x })

-- | Lens from a `Status` to its `_importHoles` field
importHoles :: Lens' Status (Map Chained ImportHole)
importHoles = lens _importHoles (\s x -> s { _importHoles = x })

-- | Lens from a `Status` to its `_verifySemanticHash` field
verifySemanticHash :: Lens' Status Bool
verifySemanticHash =
    lens
        _verifySemanticHash
        (\s x ->
            if x == _verifySemanticHash s
                then s
                else (forgetLoadedProducts s) { _verifySemanticHash = x }
        )

-- | Lens from a `Status` to its `_semanticCacheMode` field
semanticCacheMode :: Lens' Status SemanticCacheMode
semanticCacheMode =
    lens
        _semanticCacheMode
        (\s x ->
            if x == _semanticCacheMode s
                then s
                else (forgetLoadedProducts s) { _semanticCacheMode = x }
        )

-- | Lens from a `Status` to its `_remoteImportMode` field
remoteImportMode :: Lens' Status RemoteImportMode
remoteImportMode =
    lens
        _remoteImportMode
        (\s x ->
            if x == _remoteImportMode s
                then s
                else (forgetLoadedProducts s) { _remoteImportMode = x }
        )

-- | Drop in-memory products that depend on substitutions or load policy.
forgetLoadedProducts :: Status -> Status
forgetLoadedProducts s =
    s
        { _graph = []
        , _cache = Map.empty
        , _importTypes = Map.empty
        , _importRefs = Map.empty
        , _importBodies = Map.empty
        , _importRefCount = 0
        , _merkleHashCache = Map.empty
        , _importChainAliases = Map.empty
        , _resolvedAlts = Map.empty
        , _importHoles = Map.empty
        , _importSources = Map.empty
        , _collectedImportErrors = []
        , _placeholderCount = 0
        , _embeddedHoleCount = 0
        }

-- | Lens from a `Status` to its `_importSources` field
importSources :: Lens' Status (Map Chained ResolvedImportSource)
importSources = lens _importSources (\s x -> s { _importSources = x })

{-| This exception indicates that there was an internal error in Dhall's
    import-related logic

    This exception indicates that an invalid `Dhall.Syntax.Type` was provided to
    the `Dhall.input` function
-}
data InternalError = InternalError deriving (Typeable)


instance Show InternalError where
    show InternalError = unlines
        [ _ERROR <> ": Compiler bug                                                        "
        , "                                                                                "
        , "Explanation: This error message means that there is a bug in the Dhall compiler."
        , "You didn't do anything wrong, but if you would like to see this problem fixed   "
        , "then you should report the bug at:                                              "
        , "                                                                                "
        , "https://github.com/dhall-lang/dhall-haskell/issues                              "
        , "                                                                                "
        , "Please include the following text in your bug report:                           "
        , "                                                                                "
        , "```                                                                             "
        , "Header extraction failed even though the header type-checked                    "
        , "```                                                                             "
        ]
      where
        _ERROR :: String
        _ERROR = "\ESC[1;31mError\ESC[0m"

instance Exception InternalError

-- | Wrapper around `Network.HTTP.Client.HttpException`s with a prettier `Show`
-- instance
--
-- In order to keep the library API constant even when the @with-http@ Cabal
-- flag is disabled the pretty error message is pre-rendered and the real
-- 'Network.HTTP.Client.HttpException' is stored in a 'Dynamic'
data PrettyHttpException = PrettyHttpException String Dynamic
    deriving (Typeable)

instance Exception PrettyHttpException

instance Show PrettyHttpException where
  show (PrettyHttpException msg _) = msg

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
