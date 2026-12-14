{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NamedFieldPuns    #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Common subexpression elimination for Dhall 'Expr's.
--
--   @dhall --cse@, the REPL, and the language server apply this while
--   printing a term the command has already produced.  That pass does not
--   β-normalize again: normalization would substitute the new @let@s.

module Dhall.Core.CSE
    ( CSEOptions (..)
    , defaultCSEOptions
    , cse
    , csePrepare
    , prettyWithCSE
    , cseAfterNormalization
    ) where

import Data.Map.Strict (Map)
import Data.HashSet    (HashSet)
import Data.Monoid     (Sum (..))
import Data.Text       (Text)
import Data.Void       (Void)
import Dhall.Normalize (normalize)
import Dhall.Syntax
    ( Binding (..)
    , Chunks (..)
    , Expr (..)
    , FunctionBinding (..)
    , Var (..)
    , bindingExprs
    , chunkExprs
    , functionBindingExprs
    , makeBinding
    , recordFieldExprs
    , reservedIdentifiers
    , subExpressions
    )

import qualified Data.List       as List
import qualified Data.Map.Strict as Map
import qualified Dhall.Map       as DhallMap
import qualified Data.Ord        as Ord
import qualified Data.HashSet    as HashSet
import qualified Data.Text       as Text
import qualified Dhall.Syntax.Operations as Syntax
import qualified Lens.Micro      as Lens

-- | Options controlling common subexpression elimination.
data CSEOptions = CSEOptions
    { -- | Minimum size of a candidate, counting each expression node
      --   and each union alternative.  Defaults to @3@.
      cseMinNodes :: !Int
      -- | When 'csePrepare' is called directly, run β-normalization before
      --   eliminating duplicates.  Command-line, REPL, and LSP printing force
      --   this to 'False': they CSE the term already produced for display and
      --   do not normalize again.
    , cseNormalizeFirst :: !Bool
    }
    deriving (Eq, Show)

defaultCSEOptions :: CSEOptions
defaultCSEOptions =
    CSEOptions
        { cseMinNodes = 3
        , cseNormalizeFirst = True
        }

{-| Eliminate duplicate subexpressions within each lexical scope.

    Bindings are hoisted into the nearest enclosing @let@ (or wrapped in a
    new top-level @let@ when there is no enclosing binder).
-}
cse :: forall a. Ord a => CSEOptions -> Expr Void a -> Expr Void a
cse opts = transformScope
  where
    transformScope = eliminateInScope opts . prepare

    -- Walk within one scope without running elimination on every subtree.
    -- Only a binder's body is in a new scope; its value or type is not.
    prepare :: Expr Void a -> Expr Void a
    prepare expr = case expr of
        Let binding body ->
            Let
                (Lens.over bindingExprs prepare binding)
                (transformScope body)

        Lam cs fb body ->
            Lam cs
                (Lens.over functionBindingExprs prepare fb)
                (transformScope body)

        Pi cs x ty body ->
            Pi cs x
                (prepare ty)
                (transformScope body)

        other ->
            mapScopeChildren prepare other

csePrepare :: Ord a => CSEOptions -> Expr Void a -> Expr Void a
csePrepare opts expr =
    cse opts
        ( if cseNormalizeFirst opts
            then normalize expr
            else expr
        )

prettyWithCSE :: Ord a => Maybe CSEOptions -> Expr s a -> Expr s a
prettyWithCSE Nothing expr = expr
prettyWithCSE (Just opts) expr =
    Syntax.renote (csePrepare opts (Syntax.denote expr))

{-| When the expression is already β-normalized, skip normalization inside
    'csePrepare' (used by the interpreter and REPL after evaluation).
-}
cseAfterNormalization :: Maybe CSEOptions -> Maybe CSEOptions
cseAfterNormalization =
    fmap (\opts -> opts { cseNormalizeFirst = False })

-- ---------------------------------------------------------------------------
-- Per-scope elimination
-- ---------------------------------------------------------------------------

eliminateInScope :: forall a. Ord a => CSEOptions -> Expr Void a -> Expr Void a
eliminateInScope opts expr =
    go freshNames candidates [] expr
  where
    counts :: Map (Expr Void a) Int
    counts =
        Map.fromListWith (+)
            [ (sub, 1)
            | sub <- foldScopeSubtrees (:[]) expr
            ]

    usedNames :: HashSet Text
    usedNames = foldScopeSubtrees exprNames expr

    reservedNames = usedNames `HashSet.union` reservedIdentifiers

    freshNames =
        filter (not . (`HashSet.member` reservedNames))
            [ "_" <> Text.pack (show i) | i <- [(1 :: Int) ..] ]

    minNodes = max 1 (cseMinNodes opts)

    candidates =
        map snd $ List.sortOn (Ord.Down . fst)
            [ (size, e)
            | (e, count) <- Map.toList counts
            , count >= 2
            , shouldExtract e
            , let size = exprSize e
            , size >= minNodes
            ]

    -- Keep generated bindings separate until this scope is finished.
    -- Otherwise the next pass would stop at the very let we just added.
    go :: [Text] -> [Expr Void a] -> [Binding Void a] -> Expr Void a -> Expr Void a
    go (name : names) (candidate : rest) bindings current
        | occurrences >= 2 =
            go names rest
                (makeBinding name candidate : map (Lens.over bindingExprs replace) bindings)
                (replace current)
        | otherwise =
            go (name : names) rest bindings current
      where
        occurrences = countInScope candidate current
            + sum [ countInScope candidate (value binding) | binding <- bindings ]
        replace = replaceInScope candidate (Var (V name 0))
    go _ _ bindings current = foldr Let current bindings

-- ---------------------------------------------------------------------------
-- Scope-bounded traversals
-- ---------------------------------------------------------------------------

-- | Apply @f@ to each immediate child expression in the current scope.
--   Nested @let@, @λ@, and @Π@ nodes are handed to @f@ whole, so @f@ can
--   decide whether to enter the new scope.
mapScopeChildren :: (Expr Void a -> Expr Void a) -> Expr Void a -> Expr Void a
mapScopeChildren f = \case
    letBinding@Let {} ->
        f letBinding

    lambda@Lam {} ->
        f lambda

    piBinding@Pi {} ->
        f piBinding

    App a b ->
        App (f a) (f b)

    Field e label ->
        Field (f e) label

    Annot e ty ->
        Annot (f e) (f ty)

    BoolAnd a b ->
        BoolAnd (f a) (f b)

    BoolOr a b ->
        BoolOr (f a) (f b)

    BoolEQ a b ->
        BoolEQ (f a) (f b)

    BoolNE a b ->
        BoolNE (f a) (f b)

    BoolIf c l r ->
        BoolIf (f c) (f l) (f r)

    TextAppend a b ->
        TextAppend (f a) (f b)

    NaturalPlus a b ->
        NaturalPlus (f a) (f b)

    NaturalTimes a b ->
        NaturalTimes (f a) (f b)

    ListAppend a b ->
        ListAppend (f a) (f b)

    Some e ->
        Some (f e)

    Combine cs lbl l r ->
        Combine cs lbl (f l) (f r)

    CombineTypes cs l r ->
        CombineTypes cs (f l) (f r)

    Prefer cs ann l r ->
        Prefer cs ann (f l) (f r)

    RecordCompletion r ty ->
        RecordCompletion (f r) (f ty)

    Merge h t u ->
        Merge (f h) (f t) (fmap f u)

    ToMap r ty ->
        ToMap (f r) (fmap f ty)

    ShowConstructor e ->
        ShowConstructor (f e)

    Project r fields ->
        Project (f r) (fmap f fields)

    Assert e ->
        Assert (f e)

    Equivalent cs a b ->
        Equivalent cs (f a) (f b)

    With base components replacement ->
        With (f base) components (f replacement)

    ImportAlt l r ->
        ImportAlt (f l) (f r)

    Record fields ->
        Record
            ( DhallMap.mapWithKey
                (const (Lens.over recordFieldExprs f))
                fields
            )

    RecordLit fields ->
        RecordLit
            ( DhallMap.mapWithKey
                (const (Lens.over recordFieldExprs f))
                fields
            )

    Union fields ->
        Union (fmap (fmap f) fields)

    ListLit ty elems ->
        ListLit (fmap f ty) (fmap f elems)

    TextLit chunks ->
        TextLit (Lens.over chunkExprs f chunks)

    Note s e ->
        Note s (f e)

    leaf ->
        leaf

-- | Monoid fold over every subtree root in the current scope.
foldScopeSubtrees :: Monoid m => (Expr Void a -> m) -> Expr Void a -> m
foldScopeSubtrees visit expr =
    visit expr <> case expr of
        -- The binding value is in this scope.  The body is a new scope:
        -- a shadowed name in there is a different variable, so it must
        -- not be counted together with this scope.
        Let Binding{ annotation, value } _ ->
            foldMap (foldScopeSubtrees visit . snd) annotation
                <> foldScopeSubtrees visit value

        Lam _ FunctionBinding{ functionBindingAnnotation } _ ->
            foldScopeSubtrees visit functionBindingAnnotation

        Pi _ _ ty _ ->
            foldScopeSubtrees visit ty

        Record fields ->
            foldMap
                (Lens.foldMapOf recordFieldExprs (foldScopeSubtrees visit) . snd)
                (DhallMap.toList fields)

        RecordLit fields ->
            foldMap
                (Lens.foldMapOf recordFieldExprs (foldScopeSubtrees visit) . snd)
                (DhallMap.toList fields)

        Union fields ->
            foldMap (maybe mempty (foldScopeSubtrees visit)) fields

        ListLit ty elems ->
            maybe mempty (foldScopeSubtrees visit) ty
                <> foldMap (foldScopeSubtrees visit) elems

        TextLit chunks ->
            Lens.foldMapOf chunkExprs (foldScopeSubtrees visit) chunks

        App a b ->
            foldScopeSubtrees visit a <> foldScopeSubtrees visit b

        Field e _label ->
            foldScopeSubtrees visit e

        Annot e ty ->
            foldScopeSubtrees visit e <> foldScopeSubtrees visit ty

        BoolAnd a b ->
            foldScopeSubtrees visit a <> foldScopeSubtrees visit b

        BoolOr a b ->
            foldScopeSubtrees visit a <> foldScopeSubtrees visit b

        BoolEQ a b ->
            foldScopeSubtrees visit a <> foldScopeSubtrees visit b

        BoolNE a b ->
            foldScopeSubtrees visit a <> foldScopeSubtrees visit b

        BoolIf c l r ->
            foldScopeSubtrees visit c
                <> foldScopeSubtrees visit l
                <> foldScopeSubtrees visit r

        TextAppend a b ->
            foldScopeSubtrees visit a <> foldScopeSubtrees visit b

        NaturalPlus a b ->
            foldScopeSubtrees visit a <> foldScopeSubtrees visit b

        NaturalTimes a b ->
            foldScopeSubtrees visit a <> foldScopeSubtrees visit b

        ListAppend a b ->
            foldScopeSubtrees visit a <> foldScopeSubtrees visit b

        Some e ->
            foldScopeSubtrees visit e

        Combine _ _ l r ->
            foldScopeSubtrees visit l <> foldScopeSubtrees visit r

        CombineTypes _ l r ->
            foldScopeSubtrees visit l <> foldScopeSubtrees visit r

        Prefer _ _ l r ->
            foldScopeSubtrees visit l <> foldScopeSubtrees visit r

        RecordCompletion r ty ->
            foldScopeSubtrees visit r <> foldScopeSubtrees visit ty

        Merge h t u ->
            foldScopeSubtrees visit h
                <> foldScopeSubtrees visit t
                <> maybe mempty (foldScopeSubtrees visit) u

        ToMap r ty ->
            foldScopeSubtrees visit r <> maybe mempty (foldScopeSubtrees visit) ty

        ShowConstructor e ->
            foldScopeSubtrees visit e

        Project r fields ->
            foldScopeSubtrees visit r
                <> foldMap (foldScopeSubtrees visit) fields

        Assert e ->
            foldScopeSubtrees visit e

        Equivalent _ a b ->
            foldScopeSubtrees visit a <> foldScopeSubtrees visit b

        With base _ replacement ->
            foldScopeSubtrees visit base <> foldScopeSubtrees visit replacement

        ImportAlt l r ->
            foldScopeSubtrees visit l <> foldScopeSubtrees visit r

        Const _ ->
            mempty

        Var _ ->
            mempty

        Bool ->
            mempty

        BoolLit _ ->
            mempty

        Bytes ->
            mempty

        BytesLit _ ->
            mempty

        Natural ->
            mempty

        NaturalLit _ ->
            mempty

        NaturalFold ->
            mempty

        NaturalBuild ->
            mempty

        NaturalIsZero ->
            mempty

        NaturalEven ->
            mempty

        NaturalOdd ->
            mempty

        NaturalToInteger ->
            mempty

        NaturalShow ->
            mempty

        NaturalSubtract ->
            mempty

        Integer ->
            mempty

        IntegerLit _ ->
            mempty

        IntegerClamp ->
            mempty

        IntegerNegate ->
            mempty

        IntegerShow ->
            mempty

        IntegerToDouble ->
            mempty

        Double ->
            mempty

        DoubleLit _ ->
            mempty

        DoubleShow ->
            mempty

        Text ->
            mempty

        TextReplace ->
            mempty

        TextShow ->
            mempty

        Date ->
            mempty

        DateLiteral _ ->
            mempty

        DateShow ->
            mempty

        Time ->
            mempty

        TimeLiteral _ _ _ _ _ ->
            mempty

        TimeShow ->
            mempty

        TimeZone ->
            mempty

        TimeZoneLiteral _ ->
            mempty

        TimeZoneShow ->
            mempty

        List ->
            mempty

        ListBuild ->
            mempty

        ListFold ->
            mempty

        ListLength ->
            mempty

        ListHead ->
            mempty

        ListLast ->
            mempty

        ListIndexed ->
            mempty

        ListReverse ->
            mempty

        Optional ->
            mempty

        None ->
            mempty

        Embed _ ->
            mempty

        Note _ e ->
            foldScopeSubtrees visit e

countInScope :: Eq a => Expr Void a -> Expr Void a -> Int
countInScope target expr =
    getSum (foldScopeSubtrees (Sum . fromEnum . (== target)) expr)

replaceInScope
    :: Eq a
    => Expr Void a -> Expr Void a -> Expr Void a -> Expr Void a
replaceInScope old new expr
    | expr == old = new
    | otherwise   =
        case expr of
            -- Do not replace inside a nested body.  The same syntax there
            -- can refer to a different binder.
            Let binding body ->
                Let
                    (Lens.over bindingExprs (replaceInScope old new) binding)
                    body

            Lam cs fb body ->
                Lam cs
                    (Lens.over functionBindingExprs (replaceInScope old new) fb)
                    body

            Pi cs x ty body ->
                Pi cs x (replaceInScope old new ty) body

            other ->
                mapScopeChildren (replaceInScope old new) other

-- ---------------------------------------------------------------------------
-- Internal helpers
-- ---------------------------------------------------------------------------

shouldExtract :: Expr s a -> Bool
shouldExtract = \case
    Var _                 -> False
    Const _               -> False
    Bool                  -> False
    BoolLit _             -> False
    Bytes                 -> False
    BytesLit _            -> False
    Natural               -> False
    NaturalLit _          -> False
    NaturalFold           -> False
    NaturalBuild          -> False
    NaturalIsZero         -> False
    NaturalEven           -> False
    NaturalOdd            -> False
    NaturalToInteger      -> False
    NaturalShow           -> False
    NaturalSubtract       -> False
    Integer               -> False
    IntegerLit _          -> False
    IntegerClamp          -> False
    IntegerNegate         -> False
    IntegerShow           -> False
    IntegerToDouble       -> False
    Double                -> False
    DoubleLit _           -> False
    DoubleShow            -> False
    Text                  -> False
    TextLit (Chunks [] _) -> False
    TextReplace           -> False
    TextShow              -> False
    Date                  -> False
    DateLiteral _         -> False
    DateShow              -> False
    Time                  -> False
    TimeLiteral _ _ _ _ _ -> False
    TimeShow              -> False
    TimeZone              -> False
    TimeZoneLiteral _     -> False
    TimeZoneShow          -> False
    List                  -> False
    ListBuild             -> False
    ListFold              -> False
    ListLength            -> False
    ListHead              -> False
    ListLast              -> False
    ListIndexed           -> False
    ListReverse           -> False
    Optional              -> False
    None                  -> False
    Embed _               -> False
    _                     -> True

-- | Weight of an expression for the size threshold.
--
--   A union alternative with no payload is not a child 'Expr', so a bare
--   node count would treat @< A | B | C >@ as one node and skip it.  Each
--   alternative adds one, which matches the text that gets repeated.
exprSize :: Expr Void a -> Int
exprSize = getSum . Lens.foldMapOf (Lens.cosmosOf subExpressions) weight
  where
    weight (Union fields) = Sum (1 + DhallMap.size fields)
    weight _ = Sum 1

exprNames :: Expr s a -> HashSet Text
exprNames = \case
    Var (V name _) ->
        HashSet.singleton name

    Lam _ FunctionBinding{ functionBindingVariable = x } _ ->
        HashSet.singleton x

    Pi _ x _ _ ->
        HashSet.singleton x

    Let (Binding _ x _ _ _ _) _ ->
        HashSet.singleton x

    _ ->
        HashSet.empty