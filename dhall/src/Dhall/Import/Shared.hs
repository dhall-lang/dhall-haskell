{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE ScopedTypeVariables #-}

{-# OPTIONS_GHC -Wall #-}

-- | Shared-evaluation bookkeeping, twin coercions, and 'normalizeLoaded'.
module Dhall.Import.Shared
    ( LoadResult (..)
    , asInlined
    , holeFree
    , noteFree
    , unusedTwin
    , ensureImportRef
    , rememberImportBody
    , sharedImportValue
    , replaceImportBody
    , retwin
    , ensureNormalized
    , rebuildShared
    , retainedTwinAvailable
    , normalizeImportForHash
    , lookupSharedBody
    , alphaBetaNormalForIntegrityHash
    , normalizeLoaded
    , normalizeLoadedCapped
    ) where

import Control.Monad              (when)
import Control.Monad.IO.Class     (liftIO)
import Control.Monad.Trans.State.Strict (StateT)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Void                  (Void)
import Dhall.Eval                 (Quoted (..))
import Dhall.Import.Chain         (chainImportQuietly)
import Dhall.Import.Subst
    ( graftDenotedImports
    , startingTypingContext
    )
import Dhall.Import.Types
    ( Chained
    , ImportHole
    , ImportRef (..)
    , ImportSemantics (..)
    , LogFlags (..)
    , NormalizationStatus (..)
    , Status (..)
    , cache
    , importBodies
    , logWhen
    , prettyChained
    , prettyImport
    , zoom
    , _logNF
    )
import Dhall.Parser               (Src)
import Dhall.Syntax               (Expr (..), Import)
import Dhall.Util                 (LogPhase (..))
import Lens.Micro                 (toListOf)
import Unsafe.Coerce              (unsafeCoerce)

import qualified Control.Exception                as Exception
import qualified Control.Monad.State.Strict       as State
import qualified Control.Monad.Trans.Maybe        as Maybe
import qualified Data.IntMap.Lazy                 as LazyIntMap
import qualified Dhall.Context
import qualified Dhall.Core                       as Core
import qualified Dhall.Eval                       as Eval
import qualified Dhall.Map
import qualified Dhall.Syntax                     as Syntax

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
--   This must stay a value, not an error thunk: 'childValues' forces the twin
--   while pairing it with the inlined tree.
unusedTwin :: Expr s ImportRef
unusedTwin = unsafeCoerce (Core.Const Core.Sort :: Expr s Void)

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
--   @parsedImport@ and @twinExpr@ must already have this file's substitutions
--   applied.  Children were substituted in their own loads.  Under
--   'normalizeLoaded' the value is built from the twin, with each child
--   reference replaced by that child's value.  Otherwise the denoted children
--   are grafted into the selected syntax.  Both avoid copying every child at
--   every level of the import graph.  The inlined tree is not substituted
--   again: that second pass would rewrite names that survived the first.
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

            -- Denote once: the retained body and the filled-in value share
            -- that note-free tree.  Source spans stay on the twin used to
            -- pair children with the inlined expression.
            let denotedTwin = Core.denote twinExpr

            rememberImportBody ref (Core.renote denotedTwin)

            children <-
                liftIO
                    (Exception.evaluate
                        (LazyIntMap.fromList (childValues twinExpr resolvedExpr)))

            liftIO (bindChildren children denotedTwin)
        else do
            let selected = Core.denote parsedImport

            grafted <-
                Maybe.runMaybeT
                    (graftDenotedImports chained selected)

            case grafted of
                Just expr ->
                    return expr
                -- Collecting errors can leave a child as a hole, so that
                -- child is missing from '_cache'.  The inlined tree already
                -- holds the hole.  Do not substitute it again.
                Nothing ->
                    return (Core.denote resolvedExpr)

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

-- | Whether a retained twin can be evaluated for this 'Status'.
--
--   Bodies must have been kept, and every 'ImportRef' reachable from the
--   twin, including through nested bodies, must still have a body.  An
--   import-free twin needs no bodies.  A missing body falls back to
--   normalizing the inlined tree.  This does not consult
--   '_sharedEvaluation': that flag only says whether the current
--   traversal is building a twin.
retainedTwinAvailable :: Status -> Maybe (Expr Src ImportRef) -> Bool
retainedTwinAvailable status@Status { _keepImportBodies } maybeTwin =
    _keepImportBodies
        && case maybeTwin of
            Just twin ->
                twinRefsHaveBodies status twin
            Nothing ->
                False

twinRefsHaveBodies :: Status -> Expr Src ImportRef -> Bool
twinRefsHaveBodies Status { _importBodies } twin =
    go [] (importRefsOf twin)
  where
    go _ [] =
        True
    go visited (ref : rest)
        | ref `elem` visited =
            go visited rest
        | otherwise =
            case Dhall.Map.lookup ref _importBodies of
                Nothing ->
                    False
                Just body ->
                    go (ref : visited) (importRefsOf body ++ rest)

importRefsOf :: Expr s ImportRef -> [ImportRef]
importRefsOf (Embed ref) =
    [ref]
importRefsOf expression =
    concatMap importRefsOf (toListOf Syntax.subExpressions expression)

-- | Normalize an import for an integrity hash or a matching @?@ fill.
--
--   A custom normalizer sees the inlined semantics.  Otherwise a retained
--   twin is evaluated with 'normalizeLoaded' when bodies were kept.  A load
--   that did not keep bodies falls back to normalizing the inlined tree.
normalizeImportForHash
    :: Status
    -> Maybe (Core.ReifiedNormalizer Void)
    -> Maybe (Expr Src ImportRef)
    -> Expr Void Void
    -> IO (Expr Void Void)
normalizeImportForHash status customNormalizer maybeTwin inlined =
    case customNormalizer of
        Just _ ->
            Exception.evaluate (Core.normalizeWith customNormalizer inlined)
        Nothing
            | retainedTwinAvailable status maybeTwin
            , Just twin <- maybeTwin ->
                Exception.evaluate (normalizeLoaded status twin :: Expr Void Void)
            | otherwise ->
                Exception.evaluate (Core.normalize inlined)

-- | Force an import result to a normal form when a later path requires one
--   (for example, semantic integrity checks for Code imports).
--
--   A custom normalizer still sees the inlined semantics.  Otherwise a shared
--   body is evaluated with 'normalizeLoaded'.  A load that did not keep a
--   twin falls back to normalizing the inlined tree.  The stored result is
--   β-normal and keeps the original binder names.
ensureNormalized :: Chained -> ImportSemantics -> StateT Status IO ImportSemantics
ensureNormalized _ importSemantics@ImportSemantics
    { importNormalizationStatus = AlreadyNormalized } =
        return importSemantics
ensureNormalized import_ ImportSemantics { importSemantics, importEdgeHash } = do
    logWhen _logNF LogNF ("Normalizing " <> prettyChained import_)
    status@Status { _importRefs, _importBodies } <- State.get

    let maybeTwin = do
            ref <- Dhall.Map.lookup import_ _importRefs
            Dhall.Map.lookup ref _importBodies

    normalized <-
        liftIO
            ( normalizeImportForHash
                status
                (_normalizer status)
                maybeTwin
                importSemantics
            )

    let normalizedSemantics =
            ImportSemantics
                { importSemantics = normalized
                , importNormalizationStatus = AlreadyNormalized
                , importEdgeHash
                }

    zoom cache (State.modify' (Dhall.Map.insert import_ normalizedSemantics))

    return normalizedSemantics

-- | The twin body of an import loaded with 'Dhall.Import.loadWithShared'.
lookupSharedBody :: Status -> Import -> IO (Maybe (Expr Src ImportRef))
lookupSharedBody status@Status { _stack, _importRefs, _importBodies } import_ = do
    let parent = NonEmpty.head _stack
    chained <- State.evalStateT (chainImportQuietly parent import_) status
    pure $ do
        ref <- Dhall.Map.lookup chained _importRefs
        Dhall.Map.lookup ref _importBodies

-- | Log normalization of an import that is not already in normal form.
logHashNF :: Status -> Import -> IO ()
logHashNF Status { _logFlags = LogFlags { _logNF = True }, _reportLog } import_ =
    _reportLog LogNF ("Normalizing " <> prettyImport import_)
logHashNF _ _ =
    pure ()

-- | Produce the αβ-normal form required for 'Dhall.Import.hashExpression'.
--
--   The explicit normalizer argument is the one used.  A custom normalizer
--   sees the inlined semantics, even when the import is already marked
--   normalized: that mark means the stored tree is a normal form for the
--   normalizer that produced it, which may not be the one requested now.
--   'Nothing' selects the builtin normalizer.  An already-normalized import
--   then only needs α-normalization.  Otherwise the builtin normalizer
--   evaluates a retained twin when bodies were kept, even after the load
--   has restored '_sharedEvaluation'.  A load that did not keep the twin
--   normalizes the inlined semantics.
alphaBetaNormalForIntegrityHash
    :: Status
    -> Maybe (Core.ReifiedNormalizer Void)
    -> Import
    -> ImportSemantics
    -> IO (Expr Void Void)
alphaBetaNormalForIntegrityHash _ (Just customNormalizer) _ ImportSemantics
    { importSemantics
    , importNormalizationStatus = AlreadyNormalized
    } = do
        normalized <-
            Exception.evaluate (Core.normalizeWith (Just customNormalizer) importSemantics)
        Exception.evaluate (Core.alphaNormalize normalized)
alphaBetaNormalForIntegrityHash _ Nothing _ ImportSemantics
    { importSemantics
    , importNormalizationStatus = AlreadyNormalized
    } =
        pure (Core.alphaNormalize importSemantics)
alphaBetaNormalForIntegrityHash status customNormalizer import_ ImportSemantics { importSemantics } = do
    logHashNF status import_
    body <- lookupSharedBody status import_
    normalized <-
        normalizeImportForHash status customNormalizer body importSemantics
    Exception.evaluate (Core.alphaNormalize normalized)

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
--   only when the result uses it, and a later use shares that thunk.  That
--   sharing lasts for this evaluation only: the next 'normalizeLoaded' or
--   capped quote builds a fresh environment from the retained bodies.
--   Type-checking builds a separate environment from cached expression
--   semantics.  Integrity checks and a later root evaluation can therefore
--   repeat work; they do not reuse values across those phases.
--
--   This does not consult 'Status''s custom normalizer: callers that set one
--   should normalize the inlined expression instead.  An ill-kinded starting
--   context is ignored; type-checking reports that error.
normalizeLoaded :: Status -> Expr s ImportRef -> Expr t Void
normalizeLoaded status expression =
    Core.renote (dropImportRefs (quoteShared status expression))

-- | 'normalizeLoaded', or the same evaluation with quoting stopped after
--   the estimated rendered size reaches the byte budget.  'Nothing' always
--   returns a 'QuotedComplete' normal form.
normalizeLoadedCapped
    :: Maybe Int
    -> Status
    -> Expr s ImportRef
    -> Quoted (Expr t Void)
normalizeLoadedCapped Nothing status expression =
    QuotedComplete (normalizeLoaded status expression)
normalizeLoadedCapped (Just nbytes) status expression =
    (Core.renote . dropImportRefs) <$>
        Eval.quoteBounded
            nbytes
            (Eval.envNames env)
            (Eval.eval env (Core.denote expression))
  where
    env = sharedEnvironment status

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
--   The thunks form a lazy knot for one evaluation: an import is evaluated
--   the first time its reference is forced, and an unused import is not
--   evaluated.  The knot is rebuilt on every call, so a later evaluation
--   does not reuse values from an earlier one.  A missing body is an
--   invariant failure: shared evaluation requires every referenced import
--   to have a retained body.  A starting context that fails to kind-check
--   contributes no binders.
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

