{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Common subexpression elimination for Dhall 'Expr's.
--
--   Used by @dhall --cse@, the REPL, and the language server to shrink
--   repeated structure in pretty-printed output.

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
    { -- | Minimum number of syntax nodes in a candidate (including the
      --   root of the subtree).  Defaults to @3@.
      cseMinNodes :: !Int
      -- | Run β-normalization before eliminating duplicates.  Defaults to
      --   @True@ because duplicates in normal forms are more likely to be
      --   structurally equal.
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
cse opts = transformScopes
  where
    transformScopes :: Expr Void a -> Expr Void a
    transformScopes expr = case expr of
        Let binding body ->
            Let
                (Lens.over bindingExprs transformScopes binding)
                (eliminateInScope opts (transformScopes body))

        Lam cs fb body ->
            Lam cs
                (Lens.over functionBindingExprs transformScopes fb)
                (eliminateInScope opts (transformScopes body))

        Pi cs x ty body ->
            Pi cs x
                (transformScopes ty)
                (eliminateInScope opts (transformScopes body))

        other ->
            eliminateInScope opts (mapScopeChildren transformScopes other)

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
    go freshNames candidates expr
  where
    counts :: Map (Expr Void a) Int
    counts =
        Map.fromListWith (+)
            [ (sub, 1)
            | sub <- foldScopeSubtrees (:[]) expr
            ]

    usedNames :: HashSet Text
    usedNames =
        HashSet.unions (fmap exprNames (foldScopeSubtrees (:[]) expr))

    reservedNames = usedNames `HashSet.union` reservedIdentifiers

    freshNames =
        filter (not . (`HashSet.member` reservedNames))
            [ "_" <> Text.pack (show i) | i <- [(1 :: Int) ..] ]

    minNodes = max 1 (cseMinNodes opts)

    candidates =
        List.sortBy (Ord.comparing (Ord.Down . exprSize))
            [ e
            | (e, count) <- Map.toList counts
            , count >= 2
            , shouldExtract e
            , exprSize e >= minNodes
            ]

    go :: [Text] -> [Expr Void a] -> Expr Void a -> Expr Void a
    go _              []                 current = current
    go []             _                  current = current
    go (name : names) (candidate : rest) current =
        if countInScope candidate current >= 2
        then
            let body =
                    replaceInScope candidate (Var (V name 0)) current

                newExpr = Let (makeBinding name candidate) body
            in
                go names rest newExpr
        else
            go (name : names) rest current

-- ---------------------------------------------------------------------------
-- Scope-bounded traversals
-- ---------------------------------------------------------------------------

-- | Map a function over child expressions in the current scope (do not
--   descend into nested @let@/@λ@/@Π@ bodies).
mapScopeChildren :: (Expr Void a -> Expr Void a) -> Expr Void a -> Expr Void a
mapScopeChildren f = \case
    letBinding@Let {} ->
        f letBinding

    lambda@Lam {} ->
        f lambda

    piBinding@Pi {} ->
        f piBinding

    App a b ->
        App (mapScopeChildren f a) (mapScopeChildren f b)

    Field e lbl ->
        Field (mapScopeChildren f e) lbl

    Annot e ty ->
        Annot (mapScopeChildren f e) (mapScopeChildren f ty)

    BoolAnd a b ->
        BoolAnd (mapScopeChildren f a) (mapScopeChildren f b)

    BoolOr a b ->
        BoolOr (mapScopeChildren f a) (mapScopeChildren f b)

    BoolEQ a b ->
        BoolEQ (mapScopeChildren f a) (mapScopeChildren f b)

    BoolNE a b ->
        BoolNE (mapScopeChildren f a) (mapScopeChildren f b)

    BoolIf c l r ->
        BoolIf
            (mapScopeChildren f c)
            (mapScopeChildren f l)
            (mapScopeChildren f r)

    TextAppend a b ->
        TextAppend (mapScopeChildren f a) (mapScopeChildren f b)

    NaturalPlus a b ->
        NaturalPlus (mapScopeChildren f a) (mapScopeChildren f b)

    NaturalTimes a b ->
        NaturalTimes (mapScopeChildren f a) (mapScopeChildren f b)

    ListAppend a b ->
        ListAppend (mapScopeChildren f a) (mapScopeChildren f b)

    Some e ->
        Some (mapScopeChildren f e)

    Combine cs lbl l r ->
        Combine cs lbl (mapScopeChildren f l) (mapScopeChildren f r)

    CombineTypes cs l r ->
        CombineTypes cs (mapScopeChildren f l) (mapScopeChildren f r)

    Prefer cs ann l r ->
        Prefer cs ann (mapScopeChildren f l) (mapScopeChildren f r)

    RecordCompletion r ty ->
        RecordCompletion (mapScopeChildren f r) (mapScopeChildren f ty)

    Merge h t u ->
        Merge
            (mapScopeChildren f h)
            (mapScopeChildren f t)
            (fmap (mapScopeChildren f) u)

    ToMap r ty ->
        ToMap (mapScopeChildren f r) (fmap (mapScopeChildren f) ty)

    ShowConstructor e ->
        ShowConstructor (mapScopeChildren f e)

    Project r fields ->
        Project (mapScopeChildren f r) (fmap (mapScopeChildren f) fields)

    Assert e ->
        Assert (mapScopeChildren f e)

    Equivalent cs a b ->
        Equivalent cs (mapScopeChildren f a) (mapScopeChildren f b)

    With base components tail ->
        With
            (mapScopeChildren f base)
            components
            (mapScopeChildren f tail)

    ImportAlt l r ->
        ImportAlt (mapScopeChildren f l) (mapScopeChildren f r)

    Record fields ->
        Record
            ( DhallMap.mapWithKey
                (const (Lens.over recordFieldExprs (mapScopeChildren f)))
                fields
            )

    RecordLit fields ->
        RecordLit
            ( DhallMap.mapWithKey
                (const (Lens.over recordFieldExprs (mapScopeChildren f)))
                fields
            )

    Union fields ->
        Union (fmap (fmap (mapScopeChildren f)) fields)

    ListLit ty elems ->
        ListLit (fmap (mapScopeChildren f) ty) (fmap (mapScopeChildren f) elems)

    TextLit chunks ->
        TextLit (Lens.over chunkExprs (mapScopeChildren f) chunks)

    Note s e ->
        Note s (mapScopeChildren f e)

    leaf ->
        leaf

-- | Monoid fold over every subtree root in the current scope.
foldScopeSubtrees :: Monoid m => (Expr Void a -> m) -> Expr Void a -> m
foldScopeSubtrees visit expr =
    visit expr <> case expr of
        Let binding body ->
            Lens.foldMapOf bindingExprs visit binding
                <> foldScopeSubtrees visit body

        Lam _ fb _ ->
            Lens.foldMapOf functionBindingExprs visit fb

        Pi _ _ ty _ ->
            foldScopeSubtrees visit ty

        Record fields ->
            foldMap
                (Lens.foldMapOf recordFieldExprs visit . snd)
                (DhallMap.toList fields)

        RecordLit fields ->
            foldMap
                (Lens.foldMapOf recordFieldExprs visit . snd)
                (DhallMap.toList fields)

        Union fields ->
            foldMap (maybe mempty (foldScopeSubtrees visit)) fields

        ListLit ty elems ->
            maybe mempty (foldScopeSubtrees visit) ty
                <> foldMap (foldScopeSubtrees visit) elems

        TextLit chunks ->
            Lens.foldMapOf chunkExprs visit chunks

        App a b ->
            foldScopeSubtrees visit a <> foldScopeSubtrees visit b

        Field e lbl ->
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

        With base _ tail ->
            foldScopeSubtrees visit base <> foldScopeSubtrees visit tail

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
    length [ () | sub <- foldScopeSubtrees (:[]) expr, sub == target ]

replaceInScope
    :: Eq a
    => Expr Void a -> Expr Void a -> Expr Void a -> Expr Void a
replaceInScope old new expr
    | expr == old = new
    | otherwise   =
        case expr of
            Let binding body ->
                Let
                    (Lens.over bindingExprs (replaceInScope old new) binding)
                    (replaceInScope old new body)

            Lam cs fb body ->
                Lam cs fb (replaceInScope old new body)

            Pi cs x ty body ->
                Pi cs x
                    (replaceInScope old new ty)
                    (replaceInScope old new body)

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

exprSize :: Expr Void a -> Int
exprSize = length . Lens.foldMapOf (Lens.cosmosOf subExpressions) (:[])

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