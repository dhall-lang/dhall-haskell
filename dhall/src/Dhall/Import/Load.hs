{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE ScopedTypeVariables #-}

{-# OPTIONS_GHC -Wall #-}

-- | Load one import from memory, disk caches, or source.
module Dhall.Import.Load
    ( loadImport
    , loadImportWithSemanticCache
    , loadImportWithSemisemanticCache
    ) where

import Control.Monad              (when)
import Control.Monad.Catch        (finally, throwM)
import Control.Monad.IO.Class     (MonadIO (..))
import Control.Monad.Trans.State.Strict (StateT)
import Data.Maybe                 (isNothing)
import Data.Void                  (Void)
import Dhall.Import.Cache
    ( SemisemanticPayload (..)
    , attachEdgeHash
    , computeMerkleSemisemanticHash
    , rawImportEdgeHash
    , loadedProductEdgeHash
    , decodeCachedType
    , encodeExpression
    , fetchFromSemanticCache
    , fetchFromSemisemanticCache
    , restoreMerkleHash
    , writeToSemanticCache
    )
import Dhall.Import.Chain         (localToPathWith)
import Dhall.Import.Check
    ( chooseResolvedArm
    , exprHasImportAlt
    , finishTypecheckedImport
    , recomputeWellTypedHit
    , storeChildImportType
    , typecheckSubstitutedImports
    , writeCurrentImportType
    )
import Dhall.Import.Errors
    ( HashMismatch (..)
    , Imported (..)
    , MissingImports (..)
    , makeHashMismatchMessage
    , throwMissingImport
    )
import Dhall.Import.Fetch
    ( fetchBytes
    , fetchFresh
    )
import Dhall.Import.Shared
    ( LoadResult (..)
    , ensureImportRef
    , ensureNormalized
    , normalizeImportForHash
    , rememberImportBody
    , replaceImportBody
    , retwin
    )
import Dhall.Import.Subst
    ( applyStatusSubstitutions
    )
import Dhall.Import.Types
    ( Chained (..)
    , ImportErrorMode (..)
    , ImportSemantics (..)
    , NormalizationStatus (..)
    , SemanticCacheMode (..)
    , Status (..)
    , cache
    , cacheWarning
    , importHoles
    , importTypes
    , logWhen
    , merkleHashCache
    , nextPlaceholder
    , prettyChained
    , zoom
    , _logImport
    , _logTypecheck
    )
import Dhall.Parser               (Src, exprFromTextWith)
import Dhall.Syntax
    ( Chunks (..)
    , Expr (..)
    , Import (..)
    , ImportHashed (..)
    , ImportMode (..)
    , ImportType (..)
    , URL (..)
    )
import Dhall.Util                 (LogPhase (..))
import Unsafe.Coerce              (unsafeCoerce)

import qualified Control.Monad.State.Strict       as State
import qualified Data.ByteString.Lazy
import qualified Data.List.NonEmpty               as NonEmpty
import qualified Data.Text                        as Text
import qualified Data.Text.Encoding               as Encoding
import qualified Dhall.Binary
import qualified Dhall.Core                       as Core
import qualified Dhall.Crypto
import qualified Dhall.Map
import qualified Dhall.TypeCheck
import qualified System.Directory                 as Directory

-- | Load an import, resulting in a fully resolved, type-checked expression.
--   Unhashed Code imports may still be unnormalized ('TypecheckedOnly').
--   Hashed Code imports are beta-normal ('AlreadyNormalized') unless
--   '_keepVerifiedSource' is set, in which case a verified miss keeps the
--   resolved source.
--   @loadImport@ handles the \"hot\" cache in @Status@ and defers to
--   @loadImportWithSemanticCache@ for imports that aren't in the @Status@
--   cache already.
--
--   A cache hit restores the edge hash into '_merkleHashCache' and, when
--   shared evaluation is on, stores a body for the import's reference if
--   that body is missing.  A later 'Status' that reused '_cache' therefore
--   still has a twin to evaluate.
loadImport :: Chained -> StateT Status IO LoadResult
loadImport import_ = do
    Status { _cache, _importHoles } <- State.get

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
                    storeSharedBody import_ sem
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
                            storeSharedBody import_ sem
                            return (LoadOk sem)

-- | Store a shared body for this import when shared evaluation is on.
--
--   'rememberImportBody' already skips the write when bodies are not kept.
storeSharedBody :: Chained -> ImportSemantics -> StateT Status IO ()
storeSharedBody import_ sem = do
    Status { _sharedEvaluation } <- State.get
    when _sharedEvaluation $ do
        ref <- ensureImportRef import_
        rememberImportBody ref (retwin (Core.renote (importSemantics sem)))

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

                    -- The product is the cached normal form.  A later parent
                    -- key uses that integrity hash.  When verification is
                    -- off, a miss loads source instead, and that source
                    -- product keeps its own merkle edge.
                    rememberIntegrityEdge import_ semanticHash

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
                            Status
                                { _sharedEvaluation
                                , _normalizer
                                , _keepVerifiedSource
                                } <- State.get
                            -- Evaluation callers can keep the resolved source
                            -- after the hash is checked.  The cache product is
                            -- still the encoded αβ-normal form.  Callers that
                            -- return the resolved tree leave this off.
                            if _keepVerifiedSource
                                && _sharedEvaluation
                                && isNothing _normalizer
                                then verifyHashedKeepingSource sem0'
                                else do
                                    ImportSemantics{ importSemantics } <-
                                        ensureNormalized import_ sem0'
                                    finishHashed importSemantics
                        else return (LoadOk sem0')
        verifyHashedKeepingSource sem0'@ImportSemantics{ importSemantics } = do
            status@Status { _normalizer, _importRefs, _importBodies } <- State.get
            let maybeTwin = do
                    ref <- Dhall.Map.lookup import_ _importRefs
                    Dhall.Map.lookup ref _importBodies
            normalized <-
                liftIO
                    ( normalizeImportForHash
                        status
                        _normalizer
                        maybeTwin
                        importSemantics
                    )
            finishHashedBytes (Core.alphaNormalize normalized)
            return (LoadOk sem0')
        finishHashed importSemantics = do
            finishHashedBytes (Core.alphaNormalize importSemantics)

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
        finishHashedBytes alphaNormalized = do
            Status{ _reportWarning } <- State.get
            let bytes = encodeExpression alphaNormalized

            let actualHash = Dhall.Crypto.sha256Hash bytes

            let expectedHash = semanticHash

            if actualHash == expectedHash
                then do
                    zoom cacheWarning (writeToSemanticCache _reportWarning semanticHash bytes)
                    -- A verified source load must name the same product as a
                    -- later semantic-cache hit, so the parent disk key stays
                    -- stable across those two paths.
                    rememberIntegrityEdge import_ semanticHash

                else do
                    Status{ _stack } <- State.get

                    throwMissingImport (Imported _stack HashMismatch{..})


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

    -- Substitute this file's own syntax before resolving imports.  Children
    -- are substituted in their own loads.  Resolving first and substituting
    -- the inlined tree afterwards would rewrite names that survived the
    -- first substitution pass.
    parsedResolved <- applyStatusSubstitutions parsedImport

    Status { _collectedImportErrors = errorsBefore, _embeddedHoleCount = holesBefore } <-
        State.get
    Status
        { _resolveImports
        , _resolvingAltSrc = savedAltSrc
        , _resolvingAltExpr = savedAltExpr
        , _altPath = savedAltPath
        , _trackAltPath = savedTrackAltPath
        , _keptNormalizedFill = savedFill
        } <- State.get
    -- Nested files do not own the outer `?`.  An alternative inside this
    -- file must not record under that outer span or syntax.
    State.modify'
        ( \s ->
            s
                { _resolvingAltSrc = Nothing
                , _resolvingAltExpr = Nothing
                , _altPath = []
                , _trackAltPath = exprHasImportAlt parsedResolved
                , _keptNormalizedFill = False
                }
        )
    let restoreFill =
            State.modify' (\s -> s { _keptNormalizedFill = savedFill })
    -- Keep the fill flag until this file has chosen its semantics. Nested
    -- loads restore it afterward so a parent fill is not lost.
    (do
        (resolvedExpr, twinExpr, _) <-
            _resolveImports parsedResolved
                `finally`
                    State.modify'
                        ( \s ->
                            s
                                { _resolvingAltSrc = savedAltSrc
                                , _resolvingAltExpr = savedAltExpr
                                , _altPath = savedAltPath
                                , _trackAltPath = savedTrackAltPath
                                }
                        )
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

                -- Cache key: the unsubstituted syntax resolution kept, hashes
                -- of the products that loaded, and ordered fingerprints of the
                -- starting context and substitutions. Unused `?` arms are
                -- dropped first so key construction does not chain or fetch
                -- them. Type-checking and grafting use the same choice on the
                -- substituted tree, because a substitution value can introduce
                -- a `?` that the raw file does not contain. If the kept arm is
                -- unknown, skip the disk cache rather than key unused syntax,
                -- and name this file by the product that loaded so a parent key
                -- still changes when that product changes.
                maybeChosen <- chooseResolvedArm import_ parsedResolved
                -- An empty map leaves the parsed tree unchanged, so the
                -- unsubstituted key is the same choice.  A non-empty map
                -- can introduce `?`, and the disk key still names the raw
                -- selected syntax.
                maybeKey <-
                    if Dhall.Map.size _substitutions == 0
                        then return maybeChosen
                        else chooseResolvedArm import_ parsedImport

                let skipCache = do
                        loaded <-
                            typecheckFromSource
                                parsedImport
                                parsedResolved
                                maybeChosen
                                resolvedExpr
                                twinExpr
                                Nothing
                        rememberLoadedProductEdge import_ loaded
                        return loaded

                importSemantics0 <- case (maybeChosen, maybeKey) of
                    (Just chosen, Just keyImport) -> do
                        semisemanticHash <-
                            computeMerkleSemisemanticHash import_ keyImport

                        zoom merkleHashCache
                            (State.modify' (Dhall.Map.insert import_ semisemanticHash))

                        mCached <-
                            zoom cacheWarning
                                (fetchFromSemisemanticCache _reportWarning semisemanticHash)

                        case mCached of
                            Just (SemisemanticCachedType bytesStrict) -> do
                                case decodeCachedType bytesStrict of
                                    Just typ -> do
                                        logWhen _logImport LogImport ("Semisemantic cache hit (typecheck skipped): " <> prettyChained import_)
                                        Status { _stack = stackHere } <- State.get
                                        zoom importTypes
                                            (State.modify'
                                                (Dhall.Map.insert (NonEmpty.head stackHere) typ))
                                        finishTypecheckedImport
                                            maybeChosen
                                            resolvedExpr
                                            twinExpr
                                    Nothing ->
                                        recomputeWellTypedHit
                                            semisemanticHash
                                            parsedImport
                                            chosen
                                            resolvedExpr
                                            twinExpr
                                            mCached

                            Just SemisemanticWellTyped -> do
                                -- A tag-1 hit stored no type.  `recomputeWellTypedHit`
                                -- may still type-check this file from its children.
                                logWhen _logImport LogImport ("Semisemantic cache hit: " <> prettyChained import_)
                                recomputeWellTypedHit
                                    semisemanticHash
                                    parsedImport
                                    chosen
                                    resolvedExpr
                                    twinExpr
                                    mCached

                            -- Missing, corrupt, or unrecognized payload: miss path.
                            _ ->
                                typecheckFromSource
                                    parsedImport
                                    parsedResolved
                                    maybeChosen
                                    resolvedExpr
                                    twinExpr
                                    (Just semisemanticHash)
                    _ ->
                        skipCache

                return importSemantics0
        ) `finally` restoreFill
  where
    typecheckFromSource parsedImport parsedResolved maybeChosen resolvedExpr twinExpr maybeHash = do
        Status {..} <- State.get
        -- The resolved tree already has this file's substitutions applied.
        -- Substituting it again would rewrite names that survived the first
        -- pass, including names that came from already-substituted children.
        let substitutedExpr = unsafeCoerce resolvedExpr :: Expr Src Void

        case Core.shallowDenote parsedResolved of
            Embed imp -> do
                storeChildImportType imp
                case maybeHash of
                    Just semisemanticHash ->
                        writeCurrentImportType semisemanticHash
                    Nothing ->
                        return ()
                finishTypecheckedImport maybeChosen resolvedExpr twinExpr

            _ -> do
                logWhen _logTypecheck LogTypecheck ("Typechecking " <> prettyChained import_)
                checked <- case maybeChosen of
                    Just chosen ->
                        typecheckSubstitutedImports
                            _startingContext
                            chosen
                            parsedImport
                    Nothing ->
                        return Nothing
                typ <- case checked of
                    Just (Right inferred) ->
                        return (Right inferred)
                    Just (Left err) ->
                        return (Left err)
                    Nothing ->
                        return
                            ( Dhall.TypeCheck.typeWith
                                _startingContext
                                substitutedExpr
                            )
                case typ of
                    Left  err -> throwMissingImport (Imported _stack err)
                    Right inferred -> do
                        Status { _stack = stackHere } <- State.get
                        zoom importTypes
                            (State.modify'
                                (Dhall.Map.insert (NonEmpty.head stackHere) inferred))
                        return ()

                case maybeHash of
                    Just semisemanticHash ->
                        writeCurrentImportType semisemanticHash
                    Nothing ->
                        return ()

                finishTypecheckedImport maybeChosen resolvedExpr twinExpr

-- `as Text` and `as Bytes` imports aren't cached since they are well-typed and
-- normal by construction
loadImportWithSemisemanticCache import_@(Chained (Import (ImportHashed _ importType) RawText)) = do
    text <- fetchFresh importType

    -- importSemantics is alpha-beta-normal by construction!
    let importSemantics = TextLit (Chunks [] text)

    let edgeHash =
            rawImportEdgeHash
                RawText
                (Dhall.Crypto.sha256Hash (Encoding.encodeUtf8 text))

    zoom merkleHashCache (State.modify' (Dhall.Map.insert import_ edgeHash))

    rememberImportType import_ (Core.renote Text)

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

    let edgeHash = rawImportEdgeHash RawBytes (Dhall.Crypto.sha256Hash bytes)

    zoom merkleHashCache (State.modify' (Dhall.Map.insert import_ edgeHash))

    rememberImportType import_ (Core.renote Bytes)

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

    let edgeHash =
            rawImportEdgeHash
                Location
                (Dhall.Crypto.sha256Hash (encodeExpression importSemantics))

    zoom merkleHashCache (State.modify' (Dhall.Map.insert import_ edgeHash))

    rememberImportType import_ (Core.renote locationType)

    return
        ( LoadOk ImportSemantics
            { importSemantics
            , importNormalizationStatus = AlreadyNormalized
            , importEdgeHash = Nothing
            }
        )

-- | Record the known type of a raw import so a parent can reuse it.
rememberImportType
    :: Chained -> Expr Src Void -> StateT Status IO ()
rememberImportType import_ typ =
    zoom importTypes (State.modify' (Dhall.Map.insert import_ typ))

-- | Record the integrity hash as this frozen import's parent-key edge.
rememberIntegrityEdge
    :: Chained -> Dhall.Crypto.SHA256Digest -> StateT Status IO ()
rememberIntegrityEdge import_ semanticHash =
    zoom merkleHashCache
        (State.modify' (Dhall.Map.insert import_ semanticHash))

-- | Name a loaded import by its product when a syntax key is unavailable.
rememberLoadedProductEdge :: Chained -> LoadResult -> StateT Status IO ()
rememberLoadedProductEdge import_ loaded =
    case loaded of
        LoadOk ImportSemantics { importSemantics } ->
            zoom merkleHashCache
                ( State.modify'
                    ( Dhall.Map.insert
                        import_
                        (loadedProductEdgeHash importSemantics)
                    )
                )
        LoadHole _ ->
            return ()
