{-# LANGUAGE RankNTypes #-}

module Dhall.LSP.Backend.Dhall (
  FileIdentifier,
  fileIdentifierFromFilePath,
  fileIdentifierFromURI,
  hashNormalToCode,
  WellTyped,
  fromWellTyped,
  asWellTyped,
  Normal,
  fromNormal,
  asNormal,
  Cache,
  cachedImportTypes,
  cachedSemantics,
  cacheAttempted,
  sharedStatus,
  emptyCache,
  invalidate,
  invalidatePath,
  pathIdentifiers,
  mergeCache,
  canonicalLocalPath,
  childImport,
  importDigest,
  localDependencies,
  localImportPath,
  lookupCachedImport,
  DhallError(..),
  parse,
  parseWithHeader,
  load,
  loadCollected,
  typecheck,
  normalize,
  fileIdentifierFromChained,
  identifierChained
 ) where

import Dhall.Core   (Expr, Import)
import Dhall.Parser (ParserImplementation, Src)

import Control.Exception
    ( SomeAsyncException
    , SomeException
    , catch
    , fromException
    , throwIO
    , tryJust
    )
import Control.Lens                     (Lens', set, view)
import Control.Monad.IO.Class           (liftIO)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, get, put, runStateT)
import Data.Bifunctor                   (first)
import Data.IORef                       (IORef, modifyIORef', readIORef)
import Data.List.NonEmpty               (NonEmpty ((:|)))
import Data.Maybe                       (isJust, isNothing, mapMaybe)
import Data.Set                         (Set)
import Data.Text                        (Text)
import Data.Time.Clock                  (UTCTime, diffUTCTime, getCurrentTime)
import Data.Void                        (Void)
import Dhall                            (EvaluateSettings)
import Network.URI                      (URI)
import System.Directory
    ( canonicalizePath
    , doesDirectoryExist
    , doesFileExist
    , makeAbsolute
    )
import System.FilePath
    ( splitDirectories
    , takeDirectory
    , takeFileName
    , (</>)
    )

import qualified Data.Graph                  as Graph
import qualified Data.List.NonEmpty          as NonEmpty
import Data.Map.Strict                  (Map)
import qualified Data.Map.Strict             as Map
import qualified Data.Set                    as Set
import qualified Data.Text                   as Text
import qualified Dhall
import qualified Dhall.Context
import qualified Dhall.Core                  as Dhall
import qualified Dhall.Crypto
import qualified Dhall.Import                as Import
import qualified Dhall.Map
import qualified Dhall.Parser                as Dhall
import qualified Dhall.TypeCheck             as Dhall
import qualified Language.LSP.Protocol.Types as LSP.Types
import qualified Network.URI                 as URI


-- | A @FileIdentifier@ represents either a local file or a remote url.
newtype FileIdentifier = FileIdentifier Import.Chained

-- | A fetched import, already chained by the loader.
fileIdentifierFromChained :: Import.Chained -> FileIdentifier
fileIdentifierFromChained = FileIdentifier

-- | The chained import this identifier resolves from.
identifierChained :: FileIdentifier -> Import.Chained
identifierChained (FileIdentifier chained) = chained

-- | Construct a FileIdentifier from a local file path.
fileIdentifierFromFilePath :: FilePath -> FileIdentifier
fileIdentifierFromFilePath path =
  let filename = Text.pack $ takeFileName path
      directory = takeDirectory path
      components = map Text.pack . reverse . splitDirectories $ directory
      file = Dhall.File (Dhall.Directory components) filename
  in FileIdentifier $ Import.chainedFromLocalHere Dhall.Absolute file Dhall.Code

-- | Construct a FileIdentifier from a given URI. Supports only "file:" URIs.
fileIdentifierFromURI :: URI -> Maybe FileIdentifier
fileIdentifierFromURI uri
  | URI.uriScheme uri == "file:" = do
    path <- LSP.Types.uriToFilePath . LSP.Types.Uri . Text.pack
                  $ URI.uriToString id uri ""
    return $ fileIdentifierFromFilePath path
fileIdentifierFromURI _ = Nothing

-- | A well-typed expression.
newtype WellTyped = WellTyped {fromWellTyped :: Expr Src Void}

asWellTyped :: Expr Src Void -> WellTyped
asWellTyped = WellTyped

-- | A fully normalised expression.
newtype Normal = Normal {fromNormal :: Expr Src Void}

asNormal :: Expr Src Void -> Normal
asNormal = Normal

-- An import graph, represented by list of import dependencies.
type ImportGraph = [Import.Depends]

-- | A cache maps Dhall imports to loaded 'Import.ImportSemantics'. Unhashed
--   Code imports may be typechecked but not β-normal; hashed Code imports are
--   β-normal. By reusing caches we can speed up diagnostics etc. significantly!
--   A later load restores '_cache', '_importTypes', '_graph', '_importRefs',
--   '_importBodies', '_importRefCount', '_merkleHashCache',
--   '_resolvedAlts', and '_importChainAliases' onto a fresh 'Import.Status'.
data Cache =
    Cache
        { cacheGraph :: ImportGraph
        , cacheSemantics :: Dhall.Map.Map Import.Chained Import.ImportSemantics
        , cacheImportTypes :: Dhall.Map.Map Import.Chained (Expr Src Void)
        , cacheImportRefs :: Dhall.Map.Map Import.Chained Import.ImportRef
        -- ^ Stable shared-evaluation reference of each cached import.
        , cacheImportBodies :: Dhall.Map.Map Import.ImportRef (Expr Src Import.ImportRef)
        -- ^ Shared body of each cached import.  A later load restores these
        --   so 'normalizeLoaded' still has a twin after the previous 'Status'
        --   is gone.
        , cacheImportRefCount :: Int
        -- ^ Next shared reference to allocate.
        , cacheMerkleHashCache :: Dhall.Map.Map Import.Chained Dhall.Crypto.SHA256Digest
        -- ^ Edge hashes restored onto the next 'Status' so a parent rebuilt
        --   from cached children still names the same disk-cache entry.
        , cacheResolvedAlts :: Dhall.Map.Map (Import.Chained, Import.ResolvedAltKey) Import.ResolvedAltArm
        -- ^ Arm of @?@ that resolution kept, restored so a later load of a
        --   cached file still type-checks the arm that actually loaded.
        , cacheImportChainAliases :: Dhall.Map.Map Import.Chained Import.Chained
        -- ^ Header-normalized identity of each remote import, restored so a
        --   quiet @?@ fallback can test cache membership without evaluating
        --   headers.
        , cacheStartingContext :: Dhall.Context.Context (Expr Src Void)
        -- ^ Starting context of the load that produced this cache.
        , cacheSubstitutions :: Dhall.Map.Map Text (Expr Src Void)
        -- ^ Substitutions of the load that produced this cache.
        , cacheVerifySemanticHash :: Bool
        -- ^ Hash-verification setting of the load that produced this cache.
        , cacheRemoteImportMode :: Import.RemoteImportMode
        -- ^ Remote-import policy of the load that produced this cache.
        , cacheSemanticCacheMode :: Import.SemanticCacheMode
        -- ^ Semantic-cache mode of the load that produced this cache.
        , cacheEval :: Maybe (Import.Status, Expr Src Import.ImportRef)
        -- ^ Shared twin from the last load that did not use a custom
        --   normalizer.  'normalize' evaluates this instead of the inlined
        --   tree.  Invalidated imports clear it.
        , cacheAttempted :: [Import.Chained]
        -- ^ Local imports a load tried, including a failed preferred arm of
        --   @?@.  A later create or save of one of these files can change
        --   the result even when the graph has no edge for it.
        }

cachedSemantics :: Cache -> Dhall.Map.Map Import.Chained Import.ImportSemantics
cachedSemantics Cache { cacheSemantics = sem } = sem

-- | Status from the last load that kept a shared twin.
sharedStatus :: Cache -> Maybe Import.Status
sharedStatus Cache { cacheEval = twin } = fmap fst twin

cachedImportTypes :: Cache -> Dhall.Map.Map Import.Chained (Expr Src Void)
cachedImportTypes Cache { cacheImportTypes = types } = types

-- | The initial cache.
emptyCache :: Cache
emptyCache =
    Cache
        []
        Dhall.Map.empty
        Dhall.Map.empty
        Dhall.Map.empty
        Dhall.Map.empty
        0
        Dhall.Map.empty
        Dhall.Map.empty
        Dhall.Map.empty
        Dhall.Context.empty
        Dhall.Map.empty
        True
        Import.AllowRemoteImports
        Import.UseSemanticCache
        Nothing
        []

-- | Invalidate imports of the given file.
--
--   Unhashed imports of that file are always dropped, including @as Text@,
--   @as Bytes@, and @as Location@.  Hashed imports stay when the cached
--   load verified hashes, as required by
--   https://github.com/dhall-lang/dhall-lang/blob/master/standard/imports.md.
--   When hash verification was off, a hashed import is a source product, so
--   it is dropped with the unhashed imports.  Parents that depend on a
--   dropped import are invalidated transitively.
invalidate :: FileIdentifier -> Cache -> Cache
invalidate (FileIdentifier chained) Cache
    { cacheGraph = dependencies
    , cacheSemantics = sem
    , cacheImportTypes = types
    , cacheImportRefs = refs
    , cacheImportBodies = bodies
    , cacheImportRefCount = refCount
    , cacheMerkleHashCache = merkle
    , cacheResolvedAlts = alts
    , cacheImportChainAliases = aliases
    , cacheStartingContext = startingContext
    , cacheSubstitutions = substitutions
    , cacheVerifySemanticHash = verifySemanticHash
    , cacheRemoteImportMode = remoteImportMode
    , cacheSemanticCacheMode = semanticCacheMode
    , cacheAttempted = attempted
    } =
  Cache
      { cacheGraph = dependencies'
      , cacheSemantics = Dhall.Map.withoutKeys sem invalidImports
      , cacheImportTypes = Dhall.Map.withoutKeys types invalidImports
      , cacheImportRefs = refs'
      , cacheImportBodies =
            Dhall.Map.fromList
                [ (ref, body)
                | (ref, body) <- Dhall.Map.toList bodies
                , Set.member ref keptRefs
                ]
      , cacheImportRefCount = refCount
      , cacheMerkleHashCache = Dhall.Map.withoutKeys merkle invalidImports
      , cacheResolvedAlts =
            Dhall.Map.fromList
                [ (key, arm)
                | (key@(altFile, _), arm) <- Dhall.Map.toList alts
                , Set.notMember altFile invalidImports
                ]
      , cacheImportChainAliases =
            Dhall.Map.fromList
                [ (unresolved, resolved)
                | (unresolved, resolved) <- Dhall.Map.toList aliases
                , Set.notMember unresolved invalidImports
                , Set.notMember resolved invalidImports
                ]
      , cacheStartingContext = startingContext
      , cacheSubstitutions = substitutions
      , cacheVerifySemanticHash = verifySemanticHash
      , cacheRemoteImportMode = remoteImportMode
      , cacheSemanticCacheMode = semanticCacheMode
      , cacheEval = Nothing
      , cacheAttempted =
            [ child
            | child <- attempted
            , Set.notMember child invalidImports
            ]
      }
  where
    imports =
        Set.toList
            ( Set.fromList
                ( map Import.parent dependencies
                    ++ map Import.child dependencies
                    ++ Dhall.Map.keys sem
                )
            )

    adjacencyLists = foldr
                       -- add reversed edges to adjacency lists
                       (\(Import.Depends parent child) -> Map.adjust (parent :) child)
                       -- starting from the discrete graph
                       (Map.fromList [ (i,[]) | i <- imports])
                       dependencies

    (graph, importFromVertex, vertexFromImport) = Graph.graphFromEdges
      [(node, node, neighbours) | (node, neighbours) <- Map.assocs adjacencyLists]

    -- compute the reverse dependencies, i.e. the imports reachable in the transposed graph
    reachableImports import_ =
      (map ((\ (i, _, _) -> i) . importFromVertex) . concat) $
        do vertex <- vertexFromImport import_
           return (Graph.reachable graph vertex)

    sameTarget (Import.Chained left) (Import.Chained right) =
        Dhall.importType (Dhall.importHashed left)
            == Dhall.importType (Dhall.importHashed right)

    keepHashed = verifySemanticHash

    droppedDirect =
        [ import_
        | import_ <- imports
        , sameTarget chained import_
        , not keepHashed || isNothing (Dhall.hash (Dhall.importHashed (Import.chainedImport import_)))
        ]

    invalidImports =
        Set.fromList
            (droppedDirect ++ concatMap reachableImports droppedDirect)

    dependencies' = filter (\(Import.Depends parent child) -> Set.notMember parent invalidImports
                                && Set.notMember child invalidImports) dependencies

    refs' = Dhall.Map.withoutKeys refs invalidImports

    keptRefs = Set.fromList (Dhall.Map.elems refs')

-- | Identities that name @path@, including aliases that resolve to the same
--   canonical file.  The path itself is always included so a later commit
--   still drops it.
pathIdentifiers :: FilePath -> Cache -> IO [FileIdentifier]
pathIdentifiers path cache = do
    canonical <- canonicalLocalPath path
    ids <- fmap concat $ mapM canonicalIds (cacheImports cache)
    let matched =
            [ fileIdentifierFromChained chained
            | (chained, resolved) <- ids
            , resolved == canonical
            ]
    return (fileIdentifierFromFilePath path : matched)
  where

    cacheImports Cache { cacheGraph = dependencies, cacheSemantics = sem, cacheAttempted = attempted } =
        Set.toList
            ( Set.fromList
                ( map Import.parent dependencies
                    ++ map Import.child dependencies
                    ++ Dhall.Map.keys sem
                    ++ attempted
                )
            )

    canonicalIds chained =
        case localImportPath chained of
            Nothing ->
                return []
            Just getPath -> do
                resolved <- getPath >>= canonicalLocalPath
                return [(chained, resolved)]

-- | Drop imports of @path@, matching local files by canonical path so a
--   @~/@ import and a save of the same file are the same dependency.
invalidatePath :: FilePath -> Cache -> IO Cache
invalidatePath path cache = do
    ids <- pathIdentifiers path cache
    return (foldr invalidate cache ids)

-- | Combine the cache an analysis built with entries another analysis stored
--   after this one checked the cache out.  Keys already in @newer@ win.
mergeCache :: Cache -> Cache -> Cache
mergeCache newer older =
    newer
        { cacheGraph = cacheGraph newer ++ cacheGraph older
        , cacheSemantics = Dhall.Map.union (cacheSemantics newer) (cacheSemantics older)
        , cacheImportTypes = Dhall.Map.union (cacheImportTypes newer) (cacheImportTypes older)
        , cacheImportRefs = Dhall.Map.union (cacheImportRefs newer) (cacheImportRefs older)
        , cacheImportBodies = Dhall.Map.union (cacheImportBodies newer) (cacheImportBodies older)
        , cacheImportRefCount = max (cacheImportRefCount newer) (cacheImportRefCount older)
        , cacheMerkleHashCache = Dhall.Map.union (cacheMerkleHashCache newer) (cacheMerkleHashCache older)
        , cacheResolvedAlts = Dhall.Map.union (cacheResolvedAlts newer) (cacheResolvedAlts older)
        , cacheImportChainAliases = Dhall.Map.union (cacheImportChainAliases newer) (cacheImportChainAliases older)
        , cacheAttempted = cacheAttempted newer ++ cacheAttempted older
        }

-- | A Dhall error. Covers parsing, resolving of imports, typechecking and
--   normalisation.
data DhallError = ErrorInternal SomeException
                | ErrorImportSourced (Dhall.SourcedException Import.MissingImports)
                | ErrorTypecheck (Dhall.TypeError Src Void)
                | ErrorParse Dhall.ParseError

-- | Parse a Dhall expression using the given parser implementation.
parse
    :: ParserImplementation
    -> Text
    -> Either DhallError (Expr Src Dhall.Import)
parse backend = fmap snd . parseWithHeader backend

-- | Parse a Dhall expression along with its "header", i.e. whitespace and
--   comments prefixing the actual code.
parseWithHeader
    :: ParserImplementation
    -> Text
    -> Either DhallError (Dhall.Header, Expr Src Dhall.Import)
parseWithHeader backend =
    first ErrorParse . Dhall.exprAndHeaderFromTextWith backend ""

-- | Resolve all imports in an expression.
--
--   The next 'Status' reuses '_graph', '_cache', '_importTypes',
--   '_importRefs', '_importBodies', '_importRefCount',
--   '_merkleHashCache', '_resolvedAlts', and '_importChainAliases'
--   from the previous load.
load
    :: EvaluateSettings
    -> Import.RemoteImportMode
    -> FileIdentifier
    -> Expr Src Dhall.Import
    -> Cache
    -> IO (Either DhallError (Cache, Expr Src Void))
load settings remoteImportMode (FileIdentifier chained) expr cache = do
  let emptyStatus =
             set Import.remoteImportMode remoteImportMode
          .  set Import.substitutions   (view Dhall.substitutions settings)
          .  set Import.normalizer      (view Dhall.normalizer settings)
          .  set Import.startingContext (view Dhall.startingContext settings)
          .  set Import.logFlags        (view Dhall.logFlags settings)
          .  set Import.parserImplementation (view Dhall.parserImplementation settings)
          .  set Import.reportLog       (view Dhall.reportLog settings)
          $ Import.emptyStatusWithManager (view Dhall.newManager settings) ""

  let status = restoreSharedCache cache
                 $ set Import.verifySemanticHash False
                 $ set Import.stack (chained :| [])
                   emptyStatus
  let customNormalizer = isJust (view Dhall.normalizer settings)
  (do ((expr', twin), status') <- runStateT
          (if customNormalizer
              then do
                  loaded <- Import.loadWith expr
                  return (loaded, Nothing)
              else do
                  (loaded, shared) <- Import.loadWithShared expr
                  return (loaded, Just shared))
          status
      let cache' = cacheFromStatus status' twin
      return . Right $ (cache', expr'))
    `catch` (\e -> return . Left $ ErrorImportSourced e)
    `catch` (\e -> case synchronous e of
        Just failure -> return . Left $ ErrorInternal failure
        Nothing -> throwIO e)

-- | 'Nothing' for an exception that cancels the work, such as the one that
--   enforces a time limit.  Those must keep propagating.
synchronous :: SomeException -> Maybe SomeException
synchronous ex =
    case fromException ex :: Maybe SomeAsyncException of
        Just _ -> Nothing
        Nothing -> Just ex

-- | Resolve imports, keeping every failure.
--
--   Unlike 'load', this does not stop at the first missing import.  The
--   expression may contain @'Embed' ('Import.ImportHole' n)@ for those
--   failures.  A non-empty error list means the expression is not a successful
--   load.
--
--   A @Left@ result is the last-resort boundary for exceptions that escaped
--   collection (for example a raw HTTP failure); import resolution must never
--   take down the server.
loadCollected
    :: EvaluateSettings
    -> Import.RemoteImportMode
    -> FileIdentifier
    -> Expr Src Dhall.Import
    -> Cache
    -> IORef (Map Text (UTCTime, SomeException))
    -> IO (Either DhallError (Cache, Expr Src Import.ImportHole, [Import.CollectedImportError], Map Import.Chained Import.ResolvedImportSource))
loadCollected settings remoteImportMode (FileIdentifier chained) expr cache negative = do
  let emptyStatus =
             set Import.remoteImportMode remoteImportMode
          .  set Import.substitutions   (view Dhall.substitutions settings)
          .  set Import.normalizer      (view Dhall.normalizer settings)
          .  set Import.startingContext (view Dhall.startingContext settings)
          .  set Import.logFlags        (view Dhall.logFlags settings)
          .  set Import.parserImplementation (view Dhall.parserImplementation settings)
          .  set Import.reportLog       (view Dhall.reportLog settings)
          $ Import.emptyStatusWithManager (view Dhall.newManager settings) ""

  let status =
               set Import.remote
                  (rememberFailure negative "text" Import.remote (view Import.remote emptyStatus)) .
               set Import.remoteBytes
                  (rememberFailure negative "bytes" Import.remoteBytes (view Import.remoteBytes emptyStatus)) .
               set Import.stack (chained :| []) .
               set Import.importErrorMode Import.CollectErrors
                 $ restoreSharedCache cache
                 $ set Import.verifySemanticHash False
                   emptyStatus
  let customNormalizer = isJust (view Dhall.normalizer settings)
      resolve
          | customNormalizer = do
              loaded <- Import.loadWithHoles expr
              return (loaded, Nothing)
          | otherwise = do
              (loaded, shared) <- Import.loadCollectingShared expr
              return (loaded, Just shared)
  outcome <- tryJust synchronous (runStateT resolve status)
  case outcome of
    Left ex ->
      return (Left (ErrorInternal ex))
    Right ((expr', twin), status') -> do
      let cache' = cacheFromStatus status' twin
          errs = reverse (view Import.collectedImportErrors status')
          sources =
                Map.fromList (Dhall.Map.toList (view Import.importSources status'))
      return (Right (cache', expr', errs, sources))

-- | The identity the loader gave an import written in this file.
childImport :: FileIdentifier -> Cache -> Import -> Import.Chained
childImport (FileIdentifier parent) cache =
    Import.resolvedChild (cacheImportChainAliases cache) parent

-- | A hash of what an import resolved to, when the cache holds its product.
importDigest
    :: FileIdentifier -> Cache -> Import -> Maybe Dhall.Crypto.SHA256Digest
importDigest file cache imp =
    Dhall.Map.lookup (childImport file cache imp) (cacheMerkleHashCache cache)

-- | Canonical path of a local file.  A missing file still has an identity:
--   the canonical parent directory plus the file name, so creating the file
--   later matches the same dependency.
canonicalLocalPath :: FilePath -> IO FilePath
canonicalLocalPath path = do
    exists <- doesFileExist path
    if exists
        then canonicalizePath path
        else do
            let parent = takeDirectory path
            parentExists <- doesDirectoryExist parent
            if parentExists
                then (</> takeFileName path) <$> canonicalizePath parent
                else makeAbsolute path

-- | The file a local import names.
localImportPath :: Import.Chained -> Maybe (IO FilePath)
localImportPath chained =
    case Dhall.importType (Dhall.importHashed (Import.chainedImport chained)) of
        Dhall.Local prefix file -> Just (Import.localToPath prefix file)
        _ -> Nothing

-- | The local files that resolving a document's imports read, or tried to
--   read, as canonical paths.  A change to one of them can change the result.
localDependencies
    :: FileIdentifier
    -> Cache
    -> [Import.CollectedImportError]
    -> IO (Set FilePath)
localDependencies (FileIdentifier root) cache failures = do
    paths <- mapM (>>= canonicalLocalPath) (mapMaybe localImportPath (Set.toList imports))
    return (Set.fromList paths)
  where
    imports =
        Set.delete root
            ( Set.unions
                [ reach Set.empty [root]
                , failed
                , Set.fromList (cacheAttempted cache)
                ]
            )

    children =
        Map.fromListWith (++)
            [ (parent, [child])
            | Import.Depends parent child <- cacheGraph cache
            ]

    reach seen [] = seen
    reach seen (next : rest)
        | Set.member next seen = reach seen rest
        | otherwise =
            reach (Set.insert next seen) (Map.findWithDefault [] next children ++ rest)

    -- A failed import leaves no edge in the graph.
    failed =
        Set.fromList
            [ import_
            | err <- failures
            , let stack = Import.collectedStack err
            , import_ <-
                NonEmpty.toList stack
                    ++ [ Import.resolvedChild (cacheImportChainAliases cache) (NonEmpty.head stack) imp
                       | Just imp <- [Import.collectedImport err]
                       ]
            ]

-- | Skip a remote that failed in the last 30 seconds.
--
--   The original exception is rethrown so @?@ recovers only from the
--   failures the library treats as missing imports.  Collection still
--   records an input error at the import site.
rememberFailure
    :: IORef (Map Text (UTCTime, SomeException))
    -> Text
    -- ^ What is fetched.  Text and bytes can fail differently.
    -> Lens' Import.Status (Dhall.URL -> StateT Import.Status IO a)
    -- ^ Where this fetcher is installed
    -> (Dhall.URL -> StateT Import.Status IO a)
    -> Dhall.URL
    -> StateT Import.Status IO a
rememberFailure ref kind fetcher remote url = do
    let key = kind <> " " <> Text.pack (show url)
    now <- liftIO getCurrentTime
    table <- liftIO (readIORef ref)
    st <- get
    -- Keep the original exception.  Wrapping a decoding failure as
    -- 'MissingImports' would let @?@ recover from it, which the library
    -- does not do.  Collection still records an input error at the import.
    let rethrow = liftIO . throwIO
    case Map.lookup key table of
        Just (failedAt, ex)
            | diffUTCTime now failedAt < 30 ->
                rethrow ex
        _ -> do
            outcome <- liftIO (tryJust synchronous (runStateT (remote url) st))
            case outcome of
                Left ex -> do
                    liftIO (modifyIORef' ref (Map.insert key (now, ex)))
                    rethrow ex
                Right (result, st') -> do
                    -- The default fetcher installs itself without this
                    -- wrapper, so put the wrapper back for the next fetch.
                    put (set fetcher (view fetcher st) st')
                    return result

-- | Copy the reusable import maps from a previous load onto a fresh 'Status'.
--
--   Cached values already have substitutions applied, and cached types
--   depend on the starting context.  A change to either typing environment,
--   or to hash verification, remote policy, or semantic-cache mode, drops
--   the maps those settings affect.
restoreSharedCache :: Cache -> Import.Status -> Import.Status
restoreSharedCache Cache
    { cacheGraph = graph
    , cacheSemantics = sem
    , cacheImportTypes = types
    , cacheImportRefs = refs
    , cacheImportBodies = bodies
    , cacheImportRefCount = refCount
    , cacheMerkleHashCache = merkle
    , cacheResolvedAlts = alts
    , cacheImportChainAliases = aliases
    , cacheAttempted = attempted
    , cacheStartingContext = startingContext
    , cacheSubstitutions = substitutions
    , cacheVerifySemanticHash = verifySemanticHash
    , cacheRemoteImportMode = remoteImportMode
    , cacheSemanticCacheMode = semanticCacheMode
    } status
    | Import._substitutions status /= substitutions
        || Import._verifySemanticHash status /= verifySemanticHash
        || Import._remoteImportMode status /= remoteImportMode
        || Import._semanticCacheMode status /= semanticCacheMode =
        status
    | otherwise =
        let sameContext =
                Dhall.Context.toList (Import._startingContext status)
                    == Dhall.Context.toList startingContext
        in  status
                { Import._graph = graph
                , Import._cache =
                    if sameContext
                        then sem
                        else
                            fmap
                                (\cached ->
                                    cached { Import.importEdgeHash = Nothing }
                                )
                                sem
                , Import._importTypes =
                    if sameContext
                        then types
                        else Dhall.Map.empty
                , Import._importRefs = refs
                , Import._importBodies = bodies
                , Import._importRefCount = refCount
                , Import._merkleHashCache =
                    if sameContext
                        then merkle
                        else Dhall.Map.empty
                , Import._resolvedAlts = alts
                , Import._importChainAliases = aliases
                , Import._attemptedImports = attempted
                }

-- | Record the import maps and shared twin produced by a load.
cacheFromStatus
    :: Import.Status
    -> Maybe (Expr Src Import.ImportRef)
    -> Cache
cacheFromStatus status twin =
    Cache
        { cacheGraph = view Import.graph status
        , cacheSemantics = view Import.cache status
        , cacheImportTypes = view Import.importTypes status
        , cacheImportRefs = Import._importRefs status
        , cacheImportBodies = Import._importBodies status
        , cacheImportRefCount = Import._importRefCount status
        , cacheMerkleHashCache = Import._merkleHashCache status
        , cacheResolvedAlts = Import._resolvedAlts status
        , cacheImportChainAliases = Import._importChainAliases status
        , cacheStartingContext = Import._startingContext status
        , cacheSubstitutions = Import._substitutions status
        , cacheVerifySemanticHash = Import._verifySemanticHash status
        , cacheRemoteImportMode = Import._remoteImportMode status
        , cacheSemanticCacheMode = Import._semanticCacheMode status
        , cacheEval = fmap (\shared -> (status, shared)) twin
        , cacheAttempted = Import._attemptedImports status
        }

-- | Typecheck a parsed expression, using the types stored while it was loaded.
--
--   Falls back to the inlined expression when a child was not cached or a
--   custom normalizer meant the load did not keep a 'Status'.
typecheck
    :: EvaluateSettings
    -> Expr Src Import
    -> Expr Src Void
    -> Cache
    -> IO (Either DhallError (WellTyped, WellTyped))
typecheck settings parsed inlined cache =
    case cacheEval cache of
        Nothing ->
            pure (typecheckInlined settings inlined)
        Just (status, _) -> do
            checked <-
                evalStateT
                    (Import.typecheckWithAlreadyCheckedImports
                        (view Import.startingContext status)
                        parsed)
                    status
            case checked of
                Just (Right typ) ->
                    pure (Right (WellTyped inlined, WellTyped typ))
                Just (Left err) ->
                    pure (Left (ErrorTypecheck err))
                Nothing ->
                    pure (typecheckInlined settings inlined)

typecheckInlined
    :: EvaluateSettings
    -> Expr Src Void
    -> Either DhallError (WellTyped, WellTyped)
typecheckInlined settings expr =
    case Dhall.typeWith (view Dhall.startingContext settings) expr of
        Left err ->
            Left (ErrorTypecheck err)
        Right typ ->
            Right (WellTyped expr, WellTyped typ)

-- | Normalise a well-typed expression.
--
--   A custom normalizer sees the inlined tree.  Otherwise the shared twin
--   from 'load' or 'loadCollected' is evaluated, when this cache has one.
normalize :: EvaluateSettings -> Cache -> WellTyped -> Normal
normalize settings cache (WellTyped expr) =
    Normal $
        case (view Dhall.normalizer settings, cacheEval cache) of
            (Nothing, Just (status, shared)) ->
                Import.normalizeLoaded status shared
            _ ->
                Dhall.normalizeWith (view Dhall.normalizer settings) expr

-- | Given a normal expression compute the hash (using the default standard
--   version) of its alpha-normal form. Returns the hash in the format used in
--   Dhall's hash annotations (prefixed by "sha256:" and base-64 encoded).
hashNormalToCode :: Normal -> Text
hashNormalToCode (Normal expr) =
  Import.hashExpressionToCode (Dhall.denote alphaNormal)
  where alphaNormal = Dhall.alphaNormalize expr

-- | Type and value of a cached import, if both are known.
lookupCachedImport
    :: FileIdentifier
    -> Cache
    -> Import
    -> Maybe (Expr Void Void, Expr Void Void)
lookupCachedImport file cache imp =
    let chained = childImport file cache imp
    in do
        sem <- Dhall.Map.lookup chained (cachedSemantics cache)
        typ <- Dhall.Map.lookup chained (cachedImportTypes cache)
        return (Dhall.denote typ, Import.importSemantics sem)
