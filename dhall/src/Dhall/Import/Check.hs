{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE ScopedTypeVariables #-}

{-# OPTIONS_GHC -Wall #-}

-- | Compositional type-checking and recorded @?@ arms.
module Dhall.Import.Check
    ( typecheckWithAlreadyCheckedImports
    , typecheckWithAlreadyCheckedImportsBounded
    , typecheckParsedInContext
    , typecheckLoaded
    , typecheckLoadedBounded
    , chooseResolvedArm
    , recordResolvedAlt
    , storeChildImportType
    , recomputeWellTypedHit
    , finishTypecheckedImport
    , writeCurrentImportType
    , storeCompositionalImportType
    , cachedImportType
    ) where

import Control.Monad.Trans.State.Strict (StateT)
import Data.Void                  (Void)
import Dhall.Import.Cache
    ( SemisemanticPayload (..)
    , encodeExpression
    , writeToSemisemanticCache
    )
import Dhall.Import.Chain         (chainImport)
import Dhall.Import.Errors        (Imported (..), throwMissingImport)
import Dhall.Import.Shared
    ( LoadResult (..)
    , holeFree
    , sharedImportValue
    )
import Dhall.Import.Subst
    ( applyAnnotatedSubstitutions
    , applyStatusSubstitutions
    , graftDenotedImports
    , startingTypingContext
    )
import Dhall.Import.Types
    ( Chained
    , ImportHole
    , ImportRef
    , ImportSemantics (..)
    , NormalizationStatus (..)
    , ResolvedAltArm (..)
    , Status (..)
    , cacheWarning
    , importTypes
    , logWhen
    , prettyChained
    , zoom
    , _logTypecheck
    )
import Dhall.Parser               (Src)
import Dhall.Syntax               (Expr (..), Import)
import Dhall.TypeCheck            (TypeError (..))
import Dhall.Util                 (LogPhase (..))
import Lens.Micro                 (toListOf)
import Unsafe.Coerce              (unsafeCoerce)

import qualified Control.Monad.State.Strict       as State
import qualified Control.Monad.Trans.Maybe        as Maybe
import qualified Data.List.NonEmpty               as NonEmpty
import qualified Data.Map                         as Map
import qualified Dhall.Context
import qualified Dhall.Core                       as Core
import qualified Dhall.Crypto
import qualified Dhall.Map
import qualified Dhall.Syntax                     as Syntax
import qualified Dhall.TypeCheck

-- | Type-check a parsed import, leaving each child import as an 'Embed'.
--
--   The type of an 'Embed' is the type already stored for that import.  Its
--   value is the import's semantics, forced only when a @let@ or a conversion
--   needs it.  An unused arm of @?@ is dropped first: resolution already kept
--   only one arm, and the skipped arm is not in the cache.  Returns 'Nothing'
--   when a child of the kept arm has not been loaded, or when a type error
--   still mentions an import that cannot be grafted.  A type error whose
--   imports can be replaced by cached values is returned as 'Just' ('Left').
--   The caller then type-checks the fully inlined expression only when this
--   check cannot run.
--
--   Haskell-API substitutions are applied to this file before the check.
--   Those names live in 'Status', not in the starting context, so a parent
--   such as @./child.dhall : UserType@ would otherwise report @UserType@
--   unbound.  Successful checks use denoted substitution values.  A type
--   error is rebuilt with the annotated map so the substitution parse source
--   is kept.  Substitution values are import-free, so that second check
--   mentions the same imports.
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
                        | otherwise -> do
                            let typer = embedTyper types
                                context = unsafeCoerce starting
                                recheck annotated =
                                    case Dhall.TypeCheck.typeWithImports
                                            typer
                                            semantics
                                            context
                                            annotated of
                                        Left err ->
                                            Left err
                                        Right _ ->
                                            Right ()
                            checked <-
                                case budget of
                                    Nothing ->
                                        return
                                            ( fmap
                                                (\typ -> (typ, False))
                                                ( Dhall.TypeCheck.typeWithImports
                                                    typer
                                                    semantics
                                                    context
                                                    substituted
                                                )
                                            )
                                    Just nbytes ->
                                        return
                                            ( Dhall.TypeCheck.typeWithImportsBounded
                                                nbytes
                                                typer
                                                semantics
                                                context
                                                substituted
                                            )
                            case checked of
                                Left err -> do
                                    annotatedErr <-
                                        annotatedTypeError chosen recheck err
                                    fmap Left <$> graftTypeError parent annotatedErr
                                Right quoted ->
                                    return (importFreeTypeBounded quoted)

-- | Type-check a parsed fragment in an existing typing context, leaving
--   each child import as an 'Embed'.  Returns 'Nothing' when a child has
--   not been loaded, or when a type error still mentions an import that
--   cannot be grafted.  A graftable type error is returned as 'Just' ('Left').
--   When substitutions are present, that error is rebuilt with annotated
--   substitution values so the parse source is kept.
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
                            Left err -> do
                                annotatedErr <-
                                    annotatedTypeError
                                        chosen
                                        ( fmap
                                            (const ())
                                            . Dhall.TypeCheck.typeWithImportsContext
                                                (embedTyper types)
                                                semantics
                                                ctx
                                        )
                                        err
                                fmap Left <$> graftTypeError parent annotatedErr
                            Right typ ->
                                return (importFreeType typ)

-- | 'typecheckWithAlreadyCheckedImports' for the root expression, falling
--   back to 'Dhall.TypeCheck.typeWith' of the inlined tree.
--
--   The inlined tree must already include root substitutions.  Public load
--   entry points apply those substitutions once.  Applying them again here
--   would not be idempotent: substitution chaining is forward-only.
typecheckLoaded
    :: Expr Src Import
    -> Expr Src Void
    -> StateT Status IO (Either (TypeError Src Void) (Expr Src Void))
typecheckLoaded parsed inlined = do
    checked <- typecheckLoadedBounded Nothing parsed inlined
    return (fmap fst checked)

-- | Like 'typecheckLoaded', but quote the inferred type under an optional
--   byte budget.  The 'Bool' is 'True' when quoting was cut short.
--
--   A compositional type error already keeps substitution parse sources.
--   The inlined fallback type-checks the tree returned by the load, which
--   already has substitutions applied.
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

-- | Keep the arm of @?@ that resolution kept.
--
--   The parsed expression still contains both arms.  When resolution recorded
--   which arm it kept, that record is used.  The key is the file that
--   contains the alternative and that alternative's source span.  Otherwise
--   the arm that loaded is the one whose imports are all in the cache.
--   Checking the other arm would require imports that were never fetched,
--   and the caller would then type-check the inlined file instead.
chooseResolvedArm :: Chained -> Expr Src Import -> StateT Status IO (Expr Src Import)
chooseResolvedArm parent (Note src expr) = do
    Status { _resolvedAlts } <- State.get
    case (Core.shallowDenote expr, Dhall.Map.lookup (parent, src) _resolvedAlts) of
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
--   source span.  The record is keyed by the file currently being resolved
--   and that span.
recordResolvedAlt :: ResolvedAltArm -> StateT Status IO ()
recordResolvedAlt arm = do
    Status { _resolvingAltSrc, _stack } <- State.get
    case _resolvingAltSrc of
        Nothing ->
            return ()
        Just src ->
            State.modify'
                ( \s ->
                    s
                        { _resolvedAlts =
                            Dhall.Map.insert
                                (NonEmpty.head _stack, src)
                                arm
                                (_resolvedAlts s)
                        }
                )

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

-- | Rebuild a denoted type error with annotated substitution values.
--
--   The successful check uses denoted values.  Re-running the same check
--   with the annotated map keeps the parse source of a substitution.  If
--   that second check unexpectedly succeeds, the denoted error is kept.
annotatedTypeError
    :: Expr Src Import
    -> (Expr Src Import -> Either (TypeError Src Import) ())
    -> TypeError Src Import
    -> StateT Status IO (TypeError Src Import)
annotatedTypeError chosen recheck denotedErr = do
    Status { _substitutions } <- State.get
    if Dhall.Map.size _substitutions == 0
        then return denotedErr
        else do
            annotated <- applyAnnotatedSubstitutions chosen
            case recheck annotated of
                Left err ->
                    return err
                Right () ->
                    return denotedErr

-- | Replace every import in a type error with that import's cached value.
--
--   Returns 'Nothing' when a mentioned import was not loaded, so the caller
--   can fall back to the inlined checker.
graftTypeError
    :: Chained
    -> TypeError Src Import
    -> StateT Status IO (Maybe (TypeError Src Void))
graftTypeError parent err =
    Maybe.runMaybeT $ do
        context' <- graftContext parent (context err)
        current' <- graftDenotedImports parent (current err)
        message' <-
            Dhall.TypeCheck.messageExpressions
                (graftDenotedImports parent)
                (typeMessage err)
        return (TypeError context' current' message')

graftContext
    :: Chained
    -> Dhall.Context.Context (Expr Src Import)
    -> Maybe.MaybeT (StateT Status IO) (Dhall.Context.Context (Expr Src Void))
graftContext parent context = do
    pairs <-
        traverse
            (\(name, expr) -> (,) name <$> graftDenotedImports parent expr)
            (Dhall.Context.toList context)
    -- 'toList' is latest-first, the same order 'insert' rebuilds.
    return
        ( foldr
            (\(name, expr) ctx -> Dhall.Context.insert name expr ctx)
            Dhall.Context.empty
            pairs
        )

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

