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
    , exprHasImportAlt
    , typecheckSubstitutedImports
    , recordResolvedAlt
    , storeChildImportType
    , recomputeWellTypedHit
    , finishTypecheckedImport
    , writeCurrentImportType
    , storeCompositionalImportType
    , cachedImportType
    ) where

import Control.Applicative        ((<|>))
import Control.Monad              (zipWithM)
import Control.Monad.Trans.State.Strict (StateT)
import Data.Void                  (Void)
import Dhall.Eval                 (Quoted (..))
import Dhall.Import.Cache
    ( SemisemanticPayload (..)
    , encodeExpression
    , writeToSemisemanticCache
    )
import Dhall.Import.Chain         (chainImportQuietly)
import Dhall.Import.Errors        (Imported (..), throwMissingImport)
import Dhall.Import.Shared
    ( LoadResult (..)
    , holeFree
    , sharedImportValue
    )
import Dhall.Import.Subst
    ( applyAnnotatedSubstitutions
    , applyStatusSubstitutions
    , exprHasImportAlt
    , graftDenotedImports
    , startingTypingContext
    )
import Dhall.Import.Types
    ( Chained (..)
    , ImportHole
    , ImportRef
    , ImportSemantics (..)
    , NormalizationStatus (..)
    , ResolvedAltArm (..)
    , ResolvedAltKey (..)
    , Status (..)
    , cacheWarning
    , extendAltPath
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
--   unbound.  The checker substitutes first, then drops unused @?@ arms,
--   because resolution recorded those arms on the substituted tree.
--   Successful checks use denoted substitution values.  A type error is
--   rebuilt with the annotated map so the substitution parse source is kept.
--   Unused @?@ arms are dropped again after that annotated walk, because a
--   substitution value can introduce a @?@.  Substitution values are
--   import-free, so that second check mentions the same imports.
typecheckWithAlreadyCheckedImports
    :: Dhall.Context.Context (Expr Src Void)
    -> Expr Src Import
    -> StateT Status IO (Maybe (Either (TypeError Src Void) (Expr Src Void)))
typecheckWithAlreadyCheckedImports starting parsed = do
    checked <- typecheckWithAlreadyCheckedImportsBounded Nothing starting parsed
    return (fmap (fmap expectUnboundedQuote) checked)

-- | Like 'typecheckWithAlreadyCheckedImports', but quote the inferred type
--   under an optional byte budget.  'QuotedCut' is a successful check whose
--   quote did not fit; it does not request the inlined fallback.  Without a
--   budget, any successful quote is 'QuotedComplete'.
typecheckWithAlreadyCheckedImportsBounded
    :: Maybe Int
    -> Dhall.Context.Context (Expr Src Void)
    -> Expr Src Import
    -> StateT Status IO (Maybe (Either (TypeError Src Void) (Quoted (Expr Src Void))))
typecheckWithAlreadyCheckedImportsBounded budget starting parsed = do
    Status { _stack } <- State.get
    let parent = NonEmpty.head _stack
    substituted <- applyStatusSubstitutions parsed
    maybeChosen <- chooseResolvedArm parent substituted
    case maybeChosen of
        Nothing ->
            return Nothing
        Just chosen ->
            -- Annotate errors from the unsubstituted parsed tree.  After
            -- annotated substitution, unused arms are dropped again: a
            -- substitution value can introduce a @?@ that the raw file
            -- does not contain.
            typecheckSubstitutedImportsBounded budget starting chosen parsed

-- | Type-check a file whose substitutions are already applied and whose
--   unused @?@ arms have already been dropped.
--
--   @rawParsed@ is the unsubstituted parsed file used to rebuild a type
--   error.  After annotated substitution, unused @?@ arms are dropped
--   again, so this tree may still contain the arms of the original file.
typecheckSubstitutedImports
    :: Dhall.Context.Context (Expr Src Void)
    -> Expr Src Import
    -> Expr Src Import
    -> StateT Status IO (Maybe (Either (TypeError Src Void) (Expr Src Void)))
typecheckSubstitutedImports starting substituted rawParsed = do
    checked <-
        typecheckSubstitutedImportsBounded Nothing starting substituted rawParsed
    return (fmap (fmap expectUnboundedQuote) checked)

typecheckSubstitutedImportsBounded
    :: Maybe Int
    -> Dhall.Context.Context (Expr Src Void)
    -> Expr Src Import
    -> Expr Src Import
    -> StateT Status IO (Maybe (Either (TypeError Src Void) (Quoted (Expr Src Void))))
typecheckSubstitutedImportsBounded budget starting substituted rawParsed = do
    Status { _stack } <- State.get
    let parent = NonEmpty.head _stack
    available <- childrenCached parent substituted
    if not available
        then return Nothing
        else case startingTypingContext starting of
            Left err ->
                return (Just (Left err))
            Right _ -> do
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
                                checked =
                                    case budget of
                                        Nothing ->
                                            QuotedComplete <$>
                                                Dhall.TypeCheck.typeWithImports
                                                    typer
                                                    semantics
                                                    context
                                                    substituted
                                        Just nbytes ->
                                            Dhall.TypeCheck.typeWithImportsBounded
                                                nbytes
                                                typer
                                                semantics
                                                context
                                                substituted
                            case checked of
                                Left err -> do
                                    annotatedErr <-
                                        annotatedTypeError rawParsed recheck err
                                    fmap Left <$> graftTypeError parent annotatedErr
                                Right quoted ->
                                    return (importFreeTypeBounded quoted)

-- | Type-check a parsed fragment in an existing typing context, leaving
--   each child import as an 'Embed'.  Returns 'Nothing' when a child has
--   not been loaded, or when a type error still mentions an import that
--   cannot be grafted.  A graftable type error is returned as 'Just' ('Left').
--   When substitutions are present, that error is rebuilt with annotated
--   substitution values so the parse source is kept.  Unused @?@ arms are
--   dropped again after that annotated walk.
typecheckParsedInContext
    :: Dhall.TypeCheck.TypingContext Src
    -> Expr Src Import
    -> StateT Status IO (Maybe (Either (TypeError Src Void) (Expr Src Void)))
typecheckParsedInContext ctx parsed = do
    Status { _stack } <- State.get
    let parent = NonEmpty.head _stack
    substituted <- applyStatusSubstitutions parsed
    maybeChosen <- chooseResolvedArm parent substituted
    case maybeChosen of
        Nothing ->
            return Nothing
        Just chosen ->
            typecheckSubstitutedInContext ctx chosen parsed

typecheckSubstitutedInContext
    :: Dhall.TypeCheck.TypingContext Src
    -> Expr Src Import
    -> Expr Src Import
    -> StateT Status IO (Maybe (Either (TypeError Src Void) (Expr Src Void)))
typecheckSubstitutedInContext ctx substituted rawParsed = do
    Status { _stack } <- State.get
    let parent = NonEmpty.head _stack
    available <- childrenCached parent substituted
    if not available
        then return Nothing
        else do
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
                                        rawParsed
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
    return (fmap expectUnboundedQuote checked)

-- | Like 'typecheckLoaded', but quote the inferred type under an optional
--   byte budget.  'QuotedCut' means the check succeeded but the quote did not
--   fit.  Without a budget, any successful quote is 'QuotedComplete'.
--
--   A compositional type error already keeps substitution parse sources.
--   The inlined fallback type-checks the tree returned by the load, which
--   already has substitutions applied.
typecheckLoadedBounded
    :: Maybe Int
    -> Expr Src Import
    -> Expr Src Void
    -> StateT Status IO (Either (TypeError Src Void) (Quoted (Expr Src Void)))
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
                        (QuotedComplete <$>
                            Dhall.TypeCheck.typeWith _startingContext inlined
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

-- A 'Nothing' budget selects unbounded quoting on every successful path.
expectUnboundedQuote :: Quoted a -> a
expectUnboundedQuote (QuotedComplete quoted) = quoted
expectUnboundedQuote QuotedCut =
    Core.internalError "Dhall.Import.Check: an unbounded type quote was cut"

importFreeType
    :: Expr Src Import
    -> Maybe (Either (TypeError Src Void) (Expr Src Void))
importFreeType typ =
    Right <$> traverse (const Nothing) typ

importFreeTypeBounded
    :: Quoted (Expr Src Import)
    -> Maybe (Either (TypeError Src Void) (Quoted (Expr Src Void)))
importFreeTypeBounded QuotedCut =
    Just (Right QuotedCut)
importFreeTypeBounded (QuotedComplete typ) =
    fmap (fmap QuotedComplete) (importFreeType typ)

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
        child <- chainImportQuietly parentImport imp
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
--   contains the alternative and that alternative's source span together
--   with its path, then the span alone, then the path, then its syntax.
--   The combined key keeps distinct arms when two alternatives share a
--   dummy source span.  The span alone still finds a detached fragment
--   whose path numbering starts again at the fragment.  If no record
--   exists, the choice is unknown: this returns
--   'Nothing' instead of guessing from cache membership.  The caller then
--   type-checks the inlined file, and the loader skips the semisemantic
--   cache rather than keying unused syntax.
--
--   A file with no @?@ is already the syntax resolution kept, so this
--   returns that tree without rebuilding it.  Recorded arms are looked up
--   only at an actual @?@.  Call this on the same tree resolution walked.
--   After substitutions, that is the substituted syntax: a substitution
--   value can introduce a @?@ that the raw file does not contain.
chooseResolvedArm
    :: Chained -> Expr Src Import -> StateT Status IO (Maybe (Expr Src Import))
chooseResolvedArm parent expr
    | not (exprHasImportAlt expr) =
        return (Just expr)
    | otherwise =
        fmap (fmap snd) (chooseResolvedArmAt parent [] expr)

-- | Choose recorded arms under @path@.
--
--   The 'Bool' is 'True' when the returned tree is the original expression.
--   A parent shares that original node when every child is unchanged, so a
--   subtree with no remaining @?@ is not copied.
chooseResolvedArmAt
    :: Chained
    -> [Int]
    -> Expr Src Import
    -> StateT Status IO (Maybe (Bool, Expr Src Import))
chooseResolvedArmAt parent path (Note src expr) =
    case expr of
        -- Resolution records the note that immediately wraps @?@.  An outer
        -- file note is transparent here, so lookup uses that same span.
        ImportAlt left right -> do
            chosen <-
                chooseRecordedAlt
                    parent
                    path
                    (Just src)
                    (ImportAlt left right)
                    left
                    right
            return
                ( (\(_, chosenExpr) -> (False, Note src chosenExpr))
                    <$> chosen
                )
        _ -> do
            chosen <- chooseResolvedArmAt parent path expr
            return $ case chosen of
                Nothing ->
                    Nothing
                Just (True, _) ->
                    Just (True, Note src expr)
                Just (False, chosenExpr) ->
                    Just (False, Note src chosenExpr)
chooseResolvedArmAt parent path alt@(ImportAlt left right) = do
    chosen <- chooseRecordedAlt parent path Nothing alt left right
    -- The kept arm is a different node from the @?@, so the parent must
    -- rebuild even when that arm itself was shared.
    return ((\(_, chosenExpr) -> (False, chosenExpr)) <$> chosen)
chooseResolvedArmAt parent path expr = do
    let children = toListOf Syntax.subExpressions expr
    chosenChildren <-
        zipWithM
            ( \index child ->
                chooseResolvedArmAt parent (extendAltPath index path) child
            )
            [0 ..]
            children
    case sequence chosenChildren of
        Nothing ->
            return Nothing
        Just pairs
            | all fst pairs ->
                return (Just (True, expr))
            | otherwise -> do
                rebuilt <-
                    (`State.evalStateT` map snd pairs) $
                        Syntax.subExpressions (\_ -> nextChosen) expr
                return (Just (False, rebuilt))
  where
    nextChosen :: StateT [Expr Src Import] (StateT Status IO) (Expr Src Import)
    nextChosen = do
        remaining <- State.get
        case remaining of
            chosen : rest -> do
                State.put rest
                return chosen
            [] ->
                State.lift $
                    Core.internalError
                        "Dhall.Import.Check.chooseResolvedArmAt: child order"

chooseRecordedAlt
    :: Chained
    -> [Int]
    -> Maybe Src
    -> Expr Src Import
    -> Expr Src Import
    -> Expr Src Import
    -> StateT Status IO (Maybe (Bool, Expr Src Import))
chooseRecordedAlt parent path src alt left right = do
    recorded <- lookupResolvedAlt parent path src (Just alt)
    case recorded of
        Just KeptLeftArm ->
            chooseResolvedArmAt parent (extendAltPath 0 path) left
        Just KeptRightArm ->
            chooseResolvedArmAt parent (extendAltPath 1 path) right
        Nothing ->
            return Nothing

lookupResolvedAlt
    :: Chained
    -> [Int]
    -> Maybe Src
    -> Maybe (Expr Src Import)
    -> StateT Status IO (Maybe ResolvedAltArm)
lookupResolvedAlt parent path src alt = do
    Status { _resolvedAlts } <- State.get
    let bySrcPath =
            src >>= \note ->
                Dhall.Map.lookup (parent, ResolvedAltSrcPath note path) _resolvedAlts
        bySrc =
            src >>= \note ->
                Dhall.Map.lookup (parent, ResolvedAltSrc note) _resolvedAlts
        byPath =
            Dhall.Map.lookup (parent, ResolvedAltPath path) _resolvedAlts
        byExpr =
            alt >>= \expr ->
                Dhall.Map.lookup (parent, ResolvedAltExpr expr) _resolvedAlts
    -- Prefer the source span and path together.  Two alternatives can share
    -- a dummy span, and a detached fragment restarts path numbering at
    -- @[]@, so neither key is enough on its own.  The span alone still
    -- identifies a detached fragment whose path no longer matches the file.
    return (bySrcPath <|> bySrc <|> byPath <|> byExpr)

-- | Cache membership after resolution, without chaining again.
--
--   A remote import is stored under its header-normalized identity.
--   '_importChainAliases' maps the identity before that normalization onto
--   the stored key.  Re-chaining here could reject a remote or evaluate
--   headers that resolution already handled.
childrenCached :: Chained -> Expr Src Import -> StateT Status IO Bool
childrenCached parent expr = do
    Status { _cache } <- State.get
    chained <- mapM (chainImportQuietly parent) (importsOf expr)
    return (all (`Dhall.Map.member` _cache) chained)

importsOf :: Expr Src Import -> [Import]
importsOf (Embed imp) = [imp]
importsOf (Note _ e) = importsOf e
importsOf e = concatMap importsOf (toListOf Syntax.subExpressions e)

-- | Whether every import in this expression has a type in the map.
embedsHaveTypes :: Map.Map Import (Expr Src Void) -> Expr Src Import -> Bool
embedsHaveTypes types expr =
    all (`Map.member` types) (importsOf expr)

-- | Remember which arm of @?@ resolution kept.  A noted alternative is
--   keyed by its source span.  Every alternative is also keyed by its
--   path from the root of the file and by its syntax.
recordResolvedAlt :: ResolvedAltArm -> StateT Status IO ()
recordResolvedAlt arm = do
    Status { _resolvingAltSrc, _resolvingAltExpr, _altPath, _stack } <- State.get
    let parent = NonEmpty.head _stack
        insertKey key alts =
            Dhall.Map.insert (parent, key) arm alts
        withSrc alts =
            case _resolvingAltSrc of
                Nothing ->
                    alts
                Just src ->
                    insertKey (ResolvedAltSrcPath src _altPath)
                        (insertKey (ResolvedAltSrc src) alts)
        withPath alts =
            insertKey (ResolvedAltPath _altPath) alts
        withExpr alts =
            case _resolvingAltExpr of
                Nothing ->
                    alts
                Just expr ->
                    insertKey (ResolvedAltExpr expr) alts
    State.modify'
        (\s -> s { _resolvedAlts = withExpr (withPath (withSrc (_resolvedAlts s))) })

-- | Reuse the type of the one import this file contains.
--
--   The child was loaded first.  Its type is taken from '_importTypes' when
--   present, otherwise inferred from the cached value.  Raw children now
--   record their types at load time, so a wrapper can store tag 3.
storeChildImportType :: Import -> StateT Status IO ()
storeChildImportType imp = do
    Status { _stack, _cache, _importTypes } <- State.get
    let here = NonEmpty.head _stack
    child <- chainImportQuietly here imp
    maybeTyp <-
        case Dhall.Map.lookup child _importTypes of
            Just typ ->
                return (Just typ)
            Nothing ->
                case Dhall.Map.lookup child _cache of
                    Just sem ->
                        Just <$> cachedImportType child sem
                    Nothing ->
                        return Nothing
    case maybeTyp of
        Nothing ->
            return ()
        Just typ ->
            zoom importTypes (State.modify' (Dhall.Map.insert here typ))

-- | A tag-1 hit has no stored type.  Infer it from the children and, when
--   that succeeds, replace the empty marker with the type.
recomputeWellTypedHit
    :: Dhall.Crypto.SHA256Digest
    -> Expr Src Import
    -> Expr Src Import
    -> Expr Src ImportHole
    -> Expr Src ImportRef
    -> Maybe SemisemanticPayload
    -> StateT Status IO LoadResult
recomputeWellTypedHit
    semisemanticHash
    rawParsed
    chosen
    resolvedExpr
    twinExpr
    previous = do
    case Core.shallowDenote chosen of
        Embed imp ->
            storeChildImportType imp
        _ ->
            storeCompositionalImportType chosen rawParsed
    upgradeSemisemanticEntry semisemanticHash previous
    finishTypecheckedImport (Just chosen) resolvedExpr twinExpr

-- | Semantics of a type-checked file, sharing each child that is already
--   denoted.  Denoting the inlined tree instead would copy those children.
finishTypecheckedImport
    :: Maybe (Expr Src Import)
    -> Expr Src ImportHole
    -> Expr Src ImportRef
    -> StateT Status IO LoadResult
finishTypecheckedImport maybeChosen resolvedExpr twinExpr = do
    Status { _stack, _keptNormalizedFill } <- State.get
    let parent = NonEmpty.head _stack
    -- Graft the arm resolution kept. The loader already dropped unused
    -- alternatives, so this reuses that tree. If the kept arm is unknown,
    -- keep the already inlined tree.
    --
    -- A matching @missing sha256:… ? fallback@ fill replaces the inlined
    -- tree with the normalized fallback. Grafting the parsed fallback would
    -- restore the delayed child and lose that normal form, so an imported
    -- Prelude wrapper would type-check from the child's annotation instead
    -- of the filled lambda. Comparing the grafted tree with the inlined
    -- tree on every file copies both trees, including on a cache hit.
    semantics <-
        if _keptNormalizedFill
            then return (denoteResolved resolvedExpr)
            else
                case maybeChosen of
                    Just chosen ->
                        -- The loader already substituted this file and
                        -- dropped unused arms on that substituted tree.
                        -- Substituting again would rewrite names that
                        -- survived the first pass.
                        sharedImportValue
                            parent
                            chosen
                            (holeFree resolvedExpr)
                            twinExpr
                    Nothing ->
                        return (denoteResolved resolvedExpr)

    return
        ( LoadOk ImportSemantics
            { importSemantics = semantics
            , importNormalizationStatus = TypecheckedOnly
            , importEdgeHash = Nothing
            }
        )
  where
    -- Resolution walked the substituted file, so the inlined tree is
    -- already substituted.  Denote it without applying the map again.
    denoteResolved expr =
        Core.denote (holeFree expr)

-- | Rebuild a denoted type error with annotated substitution values.
--
--   The successful check uses denoted values.  Re-running the same check
--   with the annotated map keeps the parse source of a substitution.  A
--   substitution value can introduce a @?@, so unused arms are dropped
--   again after that annotated walk.  If the kept arm is unknown, or the
--   second check unexpectedly succeeds, the denoted error is kept.
annotatedTypeError
    :: Expr Src Import
    -> (Expr Src Import -> Either (TypeError Src Import) ())
    -> TypeError Src Import
    -> StateT Status IO (TypeError Src Import)
annotatedTypeError raw recheck denotedErr = do
    Status { _substitutions, _stack } <- State.get
    if Dhall.Map.size _substitutions == 0
        then return denotedErr
        else do
            annotated <- applyAnnotatedSubstitutions raw
            maybeChosen <- chooseResolvedArm (NonEmpty.head _stack) annotated
            case maybeChosen of
                Nothing ->
                    return denotedErr
                Just chosen ->
                    case recheck chosen of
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
writeCurrentImportType semisemanticHash =
    upgradeSemisemanticEntry semisemanticHash Nothing

-- | Own the valid disk payload transitions for one cache key.
--
-- A recovered type is written as tag 3. A first miss with no type is written
-- as tag 1. A tag-1 hit that still cannot recover a type is left unchanged,
-- so a warm run does not rewrite the same marker. An invalid tag-3 body is
-- replaced: tag 3 when the type is recovered, otherwise tag 1.
upgradeSemisemanticEntry
    :: Dhall.Crypto.SHA256Digest
    -> Maybe SemisemanticPayload
    -> StateT Status IO ()
upgradeSemisemanticEntry semisemanticHash previous = do
    Status { _stack, _importTypes, _reportWarning } <- State.get
    case Dhall.Map.lookup (NonEmpty.head _stack) _importTypes of
        Just typ ->
            zoom cacheWarning
                ( writeToSemisemanticCache
                    _reportWarning
                    semisemanticHash
                    ( SemisemanticCachedType
                        (encodeExpression (Core.denote typ :: Expr Void Void))
                    )
                )
        Nothing ->
            case previous of
                Just SemisemanticWellTyped ->
                    return ()
                _ ->
                    zoom cacheWarning
                        ( writeToSemisemanticCache
                            _reportWarning
                            semisemanticHash
                            SemisemanticWellTyped
                        )

-- | Type-check this file from the types of its children and store the result.
--
--   @chosenImport@ must already be the substituted syntax resolution kept.
--   @rawParsed@ is the unsubstituted parsed file used to rebuild a type
--   error.  A failure leaves the map unchanged.  On a cache hit the file is
--   already known to type-check.
storeCompositionalImportType
    :: Expr Src Import -> Expr Src Import -> StateT Status IO ()
storeCompositionalImportType chosenImport rawParsed = do
    Status { _startingContext, _stack } <- State.get
    logWhen _logTypecheck LogTypecheck ("Typechecking " <> prettyChained (NonEmpty.head _stack))
    checked <-
        typecheckSubstitutedImports
            _startingContext
            chosenImport
            rawParsed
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

