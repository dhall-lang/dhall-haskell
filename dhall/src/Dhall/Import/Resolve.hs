{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications    #-}

{-# OPTIONS_GHC -Wall #-}

-- | Walk a parsed expression, record @?@ arms, and return inlined and shared trees.
module Dhall.Import.Resolve
    ( normalizeHeadersIn
    , originHeadersLoader
    , loadWith
    , loadWithHoles
    , loadWithShared
    , loadCollectingShared
    , loadInlinedKeepingShared
    , resolveImports
    , dependencyToFile
    , exprHasHole
    ) where

import Control.Applicative        (Alternative (..))
import Control.Exception
    ( Exception
    , IOException
    , SomeException
    )
import Control.Monad              (when)
import Control.Monad.Catch        (MonadCatch (catch), finally, handle, throwM)
import Control.Monad.IO.Class     (MonadIO (..))
import Control.Monad.Trans.State.Strict (StateT)
import Data.IORef                 (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List.NonEmpty         (NonEmpty (..), nonEmpty, toList)
import Data.Maybe                 (fromMaybe)
import Data.Text                  (Text)
import Data.Text.Encoding.Error   (UnicodeException)
import Data.Void                  (Void, absurd)
import Dhall.Binary               (DecodingFailure)
import Dhall.Import.Cache
    ( encodeExpression
    , writeToSemanticCache
    )
import Dhall.Import.Chain
    ( chainImport
    , chainImportQuietly
    , localToPathWith
    )
import Dhall.Import.Check         (exprHasImportAlt, recordResolvedAlt)
import Dhall.Import.Errors
    ( CannotImportHTTPURL (..)
    , Cycle (..)
    , EnclosingImportFailed (..)
    , HashMismatch (..)
    , ImportResolutionDisabled (..)
    , Imported (..)
    , MissingEnvironmentVariable (..)
    , MissingFile (..)
    , MissingImports (..)
    , ReferentiallyOpaque (..)
    , RemoteImportsDisabled (..)
    , isInputError
    , throwMissingImport
    )
import Dhall.Import.Fetch
    ( emptyOriginHeaders
    , headersSrc
    )
import Dhall.Import.Headers
    ( normalizeHeaders
    , toOriginHeaders
    )
import Dhall.Import.Load
    ( loadImport
    )
import Dhall.Import.Shared
    ( LoadResult (..)
    , asInlined
    , rebuildShared
    , retwin
    , unusedTwin
    , ensureImportRef
    , normalizeImportForHash
    )
import Dhall.Import.Subst
    ( applyStatusSubstitutions
    )
import Dhall.Import.Types
    ( Chained (..)
    , CollectedImportError (..)
    , Depends (..)
    , ImportErrorMode (..)
    , ImportHole (..)
    , ImportRef (..)
    , ImportSemantics (..)
    , KnownImportType (..)
    , OriginHeaders
    , PrettyHttpException
    , ResolvedAltArm (..)
    , Status (..)
    , cacheWarning
    , extendAltPath
    , graph
    , logWhen
    , nextPlaceholder
    , stack
    , zoom
    , _logNF
    )
import Dhall.Parser
    ( ParseError (..)
    , SourcedException (..)
    , Src (..)
    )
import Dhall.Syntax
    ( Expr (..)
    , FilePrefix (..)
    , Import (..)
    , ImportHashed (..)
    , ImportMode (..)
    , ImportType (..)
    , URL (..)
    )
import Dhall.TypeCheck            (TypeError)
import Dhall.Util                 (LogPhase (..))
import Lens.Micro                 (toListOf)
import Unsafe.Coerce              (unsafeCoerce)

import qualified Control.Exception                as Exception
import qualified Control.Monad.State.Strict       as State
import qualified Data.List.NonEmpty               as NonEmpty
import qualified Data.Maybe                       as Maybe
import qualified Dhall.Core                       as Core
import qualified Dhall.Crypto
import qualified Dhall.Map
import qualified Dhall.Syntax                     as Syntax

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
    Status { _rootImportSrc } <- State.get
    State.modify' $ \s ->
        s { _collectedImportErrors =
                CollectedImportError
                    { collectedSrc = src
                    , collectedImport = imp
                    , collectedStack = _stack
                    , collectedErrors = es
                    , collectedKnownType = known
                    , collectedHole = hole
                    , collectedRootSrc = _rootImportSrc
                    }
                    : _collectedImportErrors s
          }
    return (Embed hole)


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

-- If the URL contains headers typecheck them and replace them with their normal
-- forms.
--
-- If an import inside the headers failed, they are returned unchanged.  The
-- error is already recorded, and 'resolveImports' sees the hole count grow.
--
-- 'loadInlinedKeepingShared' coerces the resolved headers to
-- @'Expr' 'Src' 'Void'@.  That coercion is valid only when every import in
-- the headers succeeded.  A hole left by 'CollectErrors' is not a 'Void',
-- and walking the coerced tree in 'normalizeHeaders' or @fmap absurd@ is
-- undefined.  The hole count is the signal that the coerced value must be
-- discarded: when it grew, this function returns the original URL and does
-- not inspect the loaded headers.
normalizeHeadersIn :: URL -> StateT Status IO URL
normalizeHeadersIn url@URL { headers = Just headersExpression } = do
    Status
        { _stack
        , _resolvingAltSrc = savedAltSrc
        , _resolvingAltExpr = savedAltExpr
        , _altPath = savedAltPath
        , _trackAltPath = savedTrackAltPath
        , _keptNormalizedFill = savedFill
        , _embeddedHoleCount = holesBefore
        } <- State.get
    -- Keep the outer load's shared-evaluation flag.  `loadWith` would turn it
    -- off, cache the header file with no body, and a later code import of
    -- that same file would then fail in `normalizeLoaded`.
    -- Header expressions are not the file that owns the current `?`, so a
    -- nested alternative must not record under the outer span or syntax.
    State.modify'
        ( \s ->
            s
                { _resolvingAltSrc = Nothing
                , _resolvingAltExpr = Nothing
                , _altPath = []
                , _trackAltPath = True
                , _keptNormalizedFill = False
                }
        )
    loadedExpr <-
        loadInlinedKeepingShared headersExpression
            `finally`
                State.modify'
                    ( \s ->
                        s
                            { _resolvingAltSrc = savedAltSrc
                            , _resolvingAltExpr = savedAltExpr
                            , _altPath = savedAltPath
                            , _trackAltPath = savedTrackAltPath
                            , _keptNormalizedFill = savedFill
                            }
                    )
    Status { _embeddedHoleCount = holesAfter } <- State.get
    if holesAfter /= holesBefore
        -- The coerced headers still contain holes, so they are not
        -- type-checked or replaced with a normal form.  'resolveImports'
        -- will skip the fetch.
        then return url
        else do
            let handler (e :: SomeException) = throwMissingImport (Imported _stack e)
            normalized <- liftIO $ handle handler (normalizeHeaders loadedExpr)
            return url { headers = Just (fmap absurd normalized) }

normalizeHeadersIn url = return url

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

-- | Apply 'Status' substitutions to a public load's root expression.
--
--   Nested files substitute their own parsed syntax before resolving
--   imports.  The root is not loaded through that path, so the public
--   entry points substitute it once here.  Callers then type-check the
--   unsubstituted parsed root: the checker substitutes that tree itself,
--   then drops unused @?@ arms.  The inlined fallback sees a tree that
--   already has substitutions applied.
substituteRoot :: Expr Src Import -> StateT Status IO (Expr Src Import)
substituteRoot = applyStatusSubstitutions

loadWith :: Expr Src Import -> StateT Status IO (Expr Src Void)
loadWith expression = do
    Status
        { _sharedEvaluation = saved
        , _altPath = savedPath
        , _trackAltPath = savedTrack
        } <- State.get
    State.modify' (\s -> s { _sharedEvaluation = False, _altPath = [] })
    substituted <- substituteRoot expression
    fmap (\(inlined, _, _) -> unsafeCoerce inlined) (resolveTracked substituted)
        `finally`
            State.modify'
                ( \s ->
                    s
                        { _sharedEvaluation = saved
                        , _altPath = savedPath
                        , _trackAltPath = savedTrack
                        }
                )

-- | Resolve imports and return only the inlined expression.
--
--   Unlike 'loadWith', this leaves '_sharedEvaluation' unchanged.  Nested
--   header loads use it so a shared outer load still records import bodies.
--
--   The result is coerced to @'Expr' 'Src' 'Void'@.  In 'CollectErrors' that
--   coercion is valid only when every child import succeeded: a failed
--   import is still an 'ImportHole' in the tree.  'normalizeHeadersIn'
--   therefore compares the hole count before using the result.
loadInlinedKeepingShared :: Expr Src Import -> StateT Status IO (Expr Src Void)
loadInlinedKeepingShared expression = do
    Status { _altPath = savedPath, _trackAltPath = savedTrack } <- State.get
    State.modify' (\s -> s { _altPath = [] })
    substituted <- substituteRoot expression
    fmap (\(inlined, _, _) -> unsafeCoerce inlined) (resolveTracked substituted)
        `finally`
            State.modify'
                (\s -> s { _altPath = savedPath, _trackAltPath = savedTrack })

-- | 'loadWith' for 'CollectErrors'.
--
--   Failed imports are @'Embed' ('ImportHole' n)@.  'loadWith' coerces that
--   tree to @'Expr' 'Src' 'Void'@, which is only valid when the error list is
--   empty.
loadWithHoles :: Expr Src Import -> StateT Status IO (Expr Src ImportHole)
loadWithHoles expression = do
    Status
        { _sharedEvaluation = saved
        , _altPath = savedPath
        , _trackAltPath = savedTrack
        } <- State.get
    State.modify' (\s -> s { _sharedEvaluation = False, _altPath = [] })
    substituted <- substituteRoot expression
    fmap (\(inlined, _, _) -> inlined) (resolveTracked substituted)
        `finally`
            State.modify'
                ( \s ->
                    s
                        { _sharedEvaluation = saved
                        , _altPath = savedPath
                        , _trackAltPath = savedTrack
                        }
                )

-- | Resolve imports, returning the inlined expression and a twin.
--
--   In the twin, each successfully loaded import is @'Embed' ('ImportRef' n)@.
--   The reference is stable for that import, so every use site shares one
--   thunk.  'normalizeLoaded' evaluates the twin.  'loadWith' keeps only the
--   inlined expression, which is what 'load' and @dhall resolve@ return, and
--   does not build the twin.  Hashed imports stay β-normal here unless
--   '_keepVerifiedSource' is set on the evaluation path.
loadWithShared
    :: Expr Src Import -> StateT Status IO (Expr Src Void, Expr Src ImportRef)
loadWithShared expression = do
    Status
        { _sharedEvaluation = saved
        , _altPath = savedPath
        , _trackAltPath = savedTrack
        } <- State.get
    State.modify' (\s -> s { _sharedEvaluation = True, _altPath = [] })
    substituted <- substituteRoot expression
    fmap (\(inlined, shared, _) -> (unsafeCoerce inlined, shared)) (resolveTracked substituted)
        `finally`
            State.modify'
                ( \s ->
                    s
                        { _sharedEvaluation = saved
                        , _altPath = savedPath
                        , _trackAltPath = savedTrack
                        }
                )

-- | 'loadWithShared' for 'CollectErrors'.
--
--   The inlined expression keeps 'ImportHole's.  'loadWithShared' coerces that
--   tree to @'Expr' 'Src' 'Void'@, which is only valid when every import
--   succeeded.
loadCollectingShared
    :: Expr Src Import
    -> StateT Status IO (Expr Src ImportHole, Expr Src ImportRef)
loadCollectingShared expression = do
    Status
        { _sharedEvaluation = saved
        , _altPath = savedPath
        , _trackAltPath = savedTrack
        } <- State.get
    State.modify' (\s -> s { _sharedEvaluation = True, _altPath = [] })
    substituted <- substituteRoot expression
    fmap (\(inlined, shared, _) -> (inlined, shared)) (resolveTracked substituted)
        `finally`
            State.modify'
                ( \s ->
                    s
                        { _sharedEvaluation = saved
                        , _altPath = savedPath
                        , _trackAltPath = savedTrack
                        }
                )

-- | Resolve one child after extending the current @?@ path by @index@.
--
--   A file with no @?@ writes no arm record, so the path is left unchanged
--   and the child is resolved directly.
resolveChild
    :: Int
    -> Expr Src Import
    -> StateT Status IO (Expr Src ImportHole, Expr Src ImportRef, Bool)
resolveChild index expression = do
    Status { _trackAltPath, _altPath = saved } <- State.get
    if not _trackAltPath
        then resolveImports expression
        else do
            State.modify' (\s -> s { _altPath = extendAltPath index saved })
            resolveImports expression
                `finally` State.modify' (\s -> s { _altPath = saved })

-- | Whether this load records every import it tried.  Only
--   'CollectErrors' consumers, such as the language server, read that list.
--   Fail-fast resolution, including the evaluation benchmarks, skips it.
trackingAttempts :: StateT Status IO Bool
trackingAttempts = do
    Status { _importErrorMode } <- State.get
    return (_importErrorMode == CollectErrors)

-- | Remember a local import that resolution tried.  'StateT' restores the
--   previous state when an import throws, so a failed attempt has to be
--   recorded again by the handler that catches it.
rememberAttempted :: Chained -> StateT Status IO ()
rememberAttempted child = do
    track <- trackingAttempts
    when track $
        State.modify' $ \status@Status { _attemptedImports = tried } ->
            status { _attemptedImports = child : tried }

-- | Re-record every import named by a collected resolution failure.
rememberMissingAttempts :: [SomeException] -> StateT Status IO ()
rememberMissingAttempts exceptions = do
    track <- trackingAttempts
    when track $
        mapM_ (mapM_ rememberAttempted . attemptedFromException) exceptions

-- | Imports named by a resolution exception, including nested alternatives.
attemptedFromException :: SomeException -> [Chained]
attemptedFromException exception =
    missing <> sourcedMissing <> imported
  where
    missing =
        case Exception.fromException @MissingImports exception of
            Just (MissingImports es) ->
                concatMap attemptedFromException es
            Nothing ->
                []

    sourcedMissing =
        case Exception.fromException @(SourcedException MissingImports) exception of
            Just (SourcedException _ (MissingImports es)) ->
                concatMap attemptedFromException es
            Nothing ->
                []

    imported =
        concat
            [ stackOf @MissingFile exception
            , stackOf @MissingEnvironmentVariable exception
            , stackOf @Cycle exception
            , stackOf @ReferentiallyOpaque exception
            , stackOf @HashMismatch exception
            , stackOf @ParseError exception
            , stackOf @(TypeError Src Void) exception
            , stackOf @CannotImportHTTPURL exception
            , stackOf @RemoteImportsDisabled exception
            , stackOf @ImportResolutionDisabled exception
            , stackOf @PrettyHttpException exception
            , stackOf @UnicodeException exception
            , stackOf @IOException exception
            , stackOf @DecodingFailure exception
            , stackOf @EnclosingImportFailed exception
            , stackOf @SomeException exception
            ]

    stackOf
        :: forall e. Exception e
        => SomeException
        -> [Chained]
    stackOf failure =
        case Exception.fromException @(Imported e) failure of
            Just (Imported importStack _) ->
                toList importStack
            Nothing ->
                case Exception.fromException @(SourcedException (Imported e)) failure of
                    Just (SourcedException _ (Imported importStack _)) ->
                        toList importStack
                    Nothing ->
                        []

rememberNotedImport :: Expr Src Import -> StateT Status IO ()
rememberNotedImport expr = do
    track <- trackingAttempts
    when track $
        case Core.shallowDenote expr of
            Embed imp -> do
                Status { _stack } <- State.get
                child <- chainImportQuietly (NonEmpty.head _stack) imp
                rememberAttempted child
            ImportAlt left right -> do
                rememberNotedImport left
                rememberNotedImport right
            _ ->
                return ()

-- | Record whether this tree needs @?@ path tracking, then resolve it.
resolveTracked
    :: Expr Src Import
    -> StateT Status IO (Expr Src ImportHole, Expr Src ImportRef, Bool)
resolveTracked expression = do
    State.modify' (\s -> s { _trackAltPath = exprHasImportAlt expression })
    resolveImports expression

resolveImports
    :: Expr Src Import
    -> StateT Status IO (Expr Src ImportHole, Expr Src ImportRef, Bool)
resolveImports expr₀ = case expr₀ of
  Embed import₀ -> do
    Status {..} <- State.get

    let parent = NonEmpty.head _stack

    child <- chainImport parent import₀

    -- 'Status {..}' above is the state before chaining.  For a URL import,
    -- 'chainImport' resolves the headers and may embed holes.  Read the
    -- count again afterwards.  '_embeddedHoleCount' is still the pre-chain
    -- value, so the comparison below sees holes that header resolution
    -- added.  Re-binding 'Status {..}' here would make both sides the new
    -- count.
    Status { _embeddedHoleCount = holesAfter } <- State.get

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

    rememberAttempted child

    let stackWithChild = NonEmpty.cons child _stack

    zoom stack (State.put stackWithChild)
    loaded <-
        if holesAfter /= _embeddedHoleCount
            -- An import inside the headers of this URL failed.  Its error is
            -- already recorded, so the URL is not fetched and becomes a hole.
            -- '_embeddedHoleCount' is the count from before 'chainImport';
            -- 'holesAfter' is the count after it.
            then fmap LoadHole nextPlaceholder
            else loadImport child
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
    Status
        { _insideImportAlt = wasInside
        , _resolvingAltExpr = savedAltExpr
        } <- State.get
    State.modify'
        ( \s ->
            s
                { _insideImportAlt = True
                , _resolvingAltExpr = Just (ImportAlt a b)
                }
        )
    let restore =
            State.modify'
                ( \s ->
                    s
                        { _insideImportAlt = wasInside
                        , _resolvingAltExpr = savedAltExpr
                        }
                )
    result <-
        (do kept <- resolveChild 0 a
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
              -- 'catch' on 'StateT' restores the state from before the left
              -- arm, so a missing preferred file would otherwise leave no
              -- record that creating it can change the result.
              rememberMissingAttempts es₀
              rememberNotedImport a
              Status { _embeddedHoleCount = holesBefore } <- State.get
              (inlined, shared, copied) <- resolveChild 1 b `catch` handler₁
              recordResolvedAlt KeptRightArm
              Status { _embeddedHoleCount = holesAfter } <- State.get

              -- If the left side was a frozen import
              -- and the right side succeeded
              -- populate the semantic cache.
              case findImportHash a of
                Just hash
                    | holesAfter /= holesBefore ->
                        return (inlined, shared, copied)
                    | otherwise -> do
                    Status { _reportWarning, _verifySemanticHash } <- State.get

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
                            -- evaluates the twin when bodies were kept; a custom
                            -- normalizer, or a load with no twin, still walks
                            -- the inlined tree.
                            status <- State.get
                            normalized <-
                                liftIO
                                    ( normalizeImportForHash
                                        status
                                        (_normalizer status)
                                        (Just shared)
                                        (Core.denote (unsafeCoerce inlined :: Expr Src Void))
                                    )

                            let alphaNormalized = Core.alphaNormalize normalized

                            let bytes = encodeExpression alphaNormalized

                            let actualHash = Dhall.Crypto.sha256Hash bytes

                            if actualHash == hash
                                then do
                                    zoom cacheWarning
                                        (writeToSemanticCache _reportWarning hash bytes)

                                    -- The cache stores the alpha-beta-normal form.
                                    -- The inlined result keeps the original binder
                                    -- names, matching a hashed source load. A later
                                    -- semantic-cache hit still returns the alpha names
                                    -- stored on disk.
                                    let normalForm = asInlined (Core.renote normalized)
                                    State.modify' (\s -> s { _keptNormalizedFill = True })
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
              | otherwise = do
                  -- 'catch' restored the state from before the right arm, so
                  -- record that arm's attempts before the combined failure
                  -- leaves this alternative.
                  rememberMissingAttempts es₁
                  rememberNotedImport b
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
                  then do
                      rememberMissingAttempts es
                      rememberNotedImport b
                      substitutePlaceholder a b es >>= both
                  else throwM (SourcedException a (MissingImports es))
      -- Reading, fetching and decoding failures are not 'MissingImports',
      -- so outside 'CollectErrors' they propagate unchanged.
      let collectInputError (failure :: SomeException) = do
              Status { _importErrorMode, _insideImportAlt } <- State.get
              if _importErrorMode == CollectErrors && not _insideImportAlt
                      && isInputError failure
                  then do
                      rememberMissingAttempts [failure]
                      rememberNotedImport b
                      substitutePlaceholder a b [failure] >>= both
                  else throwM failure

      -- A handler written after a lambda becomes part of the lambda's body,
      -- so this one is applied from the outside to cover the whole resolution.
      handle collectInputError $ (do
          Status { _resolvingAltSrc = savedAltSrc, _stack, _rootImportSrc = savedRoot } <- State.get
          case Core.shallowDenote b of
              ImportAlt _ _ ->
                  State.modify' (\s -> s { _resolvingAltSrc = Just a })
              _ ->
                  return ()
          case (NonEmpty.tail _stack, Core.shallowDenote b) of
              ([], Embed _) ->
                  State.modify' (\s -> s { _rootImportSrc = Just a })
              _ ->
                  return ()
          resolved <-
              resolveImports b
                  `finally` State.modify'
                      ( \s ->
                          s
                            { _resolvingAltSrc = savedAltSrc
                            , _rootImportSrc = savedRoot
                            }
                      )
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
                      SourcedException _ (MissingImports es) -> do
                          rememberMissingAttempts es
                          rememberNotedImport b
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
      (bindingInlined, bindingShared, bindingCopied, nextIndex) <- pairBinding binding
      (bodyInlined, bodyShared, bodyCopied) <- resolveChild nextIndex body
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
      (bodyInlined, bodyShared, bodyCopied) <- resolveChild 1 body
      let inlined = Lam cs bindingInlined bodyInlined
      return $
          if bindingCopied || bodyCopied
              then (inlined, Lam cs bindingShared bodyShared, True)
              else (inlined, retwin inlined, False)
  Field record selector -> do
      (recordInlined, recordShared, copied) <- resolveChild 0 record
      let inlined = Field recordInlined selector
      return $
          if copied
              then (inlined, Field recordShared selector, True)
              else (inlined, retwin inlined, False)
  expression           -> do
      Status { _sharedEvaluation } <- State.get
      indexRef <- liftIO (newIORef (0 :: Int))
      let resolveNext child = do
              index <- liftIO (readIORef indexRef)
              liftIO (writeIORef indexRef (index + 1))
              resolveChild index child
      if not _sharedEvaluation
          then do
              inlined <- Syntax.unsafeSubExpressions
                  (fmap (\(child, _, _) -> child) . resolveNext)
                  expression
              return (inlined, retwin inlined, False)
          else do
              copiedRef <- liftIO (newIORef False)
              sharedChildren <- liftIO (newIORef [])
              inlined <- Syntax.unsafeSubExpressions
                  (\child -> do
                      (childInlined, childShared, childCopied) <- resolveNext child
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
    indexRef <- liftIO (newIORef (0 :: Int))
    pairs <-
        traverse
            ( \field -> do
                index <- liftIO (readIORef indexRef)
                liftIO (writeIORef indexRef (index + 1))
                pairRecordField index field
            )
            fields
    let inlined = make (fmap (\(field, _, _) -> field) pairs)
        copied = any (\(_, _, childCopied) -> childCopied) pairs
    return $
        if copied
            then (inlined, make (fmap (\(_, field, _) -> field) pairs), True)
            else (inlined, retwin inlined, False)

pairBinding
    :: Syntax.Binding Src Import
    -> StateT Status IO (Syntax.Binding Src ImportHole, Syntax.Binding Src ImportRef, Bool, Int)
pairBinding (Syntax.Binding src0 name src1 annotation src2 bound) = do
    annotationPair <- traverse (pairAnnotation 0) annotation
    let boundIndex = case annotation of
            Nothing -> 0
            Just _ -> 1
    (boundInlined, boundShared, boundCopied) <- resolveChild boundIndex bound
    let inlinedAnnotation = fmap (\(annotationInlined, _, _) -> annotationInlined) annotationPair
        annotationCopied = any (\(_, _, childCopied) -> childCopied) annotationPair
        inlined =
            Syntax.Binding src0 name src1 inlinedAnnotation src2 boundInlined
        nextIndex = boundIndex + 1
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
                , nextIndex
                )
            else (inlined, retwinBinding inlined, False, nextIndex)
  where
    retwinBinding :: Syntax.Binding Src ImportHole -> Syntax.Binding Src ImportRef
    retwinBinding = unsafeCoerce

    pairAnnotation index (src, expr) = do
        (inlined, shared, copied) <- resolveChild index expr
        let noted = (src, inlined)
        return $
            if copied
                then (noted, (src, shared), True)
                else (noted, (src, retwin inlined), False)

pairRecordField
    :: Int
    -> Syntax.RecordField Src Import
    -> StateT Status IO
        ( Syntax.RecordField Src ImportHole
        , Syntax.RecordField Src ImportRef
        , Bool
        )
pairRecordField index (Syntax.RecordField src0 expr src1 src2) = do
    (inlined, shared, copied) <- resolveChild index expr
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
    (inlined, shared, copied) <- resolveChild 0 annotation
    let binding = Syntax.FunctionBinding src0 name src1 src2 inlined
    return $
        if copied
            then (binding, Syntax.FunctionBinding src0 name src1 src2 shared, True)
            else (binding, retwinFunctionBinding binding, False)
  where
    retwinFunctionBinding
        :: Syntax.FunctionBinding Src ImportHole -> Syntax.FunctionBinding Src ImportRef
    retwinFunctionBinding = unsafeCoerce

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

