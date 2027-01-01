module Dhall.LSP.Backend.Typing
    ( annotateLet
    , annotateLetExpr
    , Binder
    , bindingScope
    , contextOf
    , exprAt
    , needsImport
    , needsUnavailable
    , normalizedAt
    , normalizeScoped
    , scopedNormalize
    , selectionScope
    , splitMultiLetSrc
    , srcAt
    , typeAt
    , typeAtExpr
    , typeAtExprWithContext
    , typeAtExprWithContextBounded
    ) where

import Dhall.Core
    ( Binding (..)
    , Const (..)
    , Expr (..)
    , FunctionBinding (..)
    , Var (..)
    , freeIn
    , subExpressions
    )
import Dhall.Eval      (Quoted (..))
import Dhall.Parser    (Src (..))
import Dhall.TypeCheck
    ( TypeError (..)
    , TypingContext
    , emptyTypingContext
    , extendBinder
    , extendLet
    , extendSlot
    , normalizeWithContext
    , normalizeWithContextBounded
    , typeWithContext
    , typeWithContextBounded
    )

import Control.Applicative ((<|>))
import Control.Lens        (toListOf)
import Control.Monad       (foldM)
import Data.Bifunctor      (first)
import Data.List           (foldl')
import Data.Maybe          (maybeToList)
import Data.Text           (Text)
import Data.Void           (Void)

import qualified Data.Text as Text

import Dhall.LSP.Backend.Dhall       (WellTyped, fromWellTyped)
import Dhall.LSP.Backend.Diagnostics (Position, Range (..), exactRangeFromDhall)
import Dhall.LSP.Backend.Parsing
    ( getForallIdentifier
    , getLamIdentifier
    , getLetAnnot
    , getLetIdentifier
    , getLetInner
    )

-- | Find the type of the subexpression at the given position. Assumes that the
--   input expression is well-typed. Also returns the Src descriptor containing
--   that subexpression if possible.
typeAt :: Text -> Position -> WellTyped -> Either String (Maybe Src, Expr Src Void)
typeAt txt pos expr = typeAtExpr txt pos (fromWellTyped expr)

-- | Like 'typeAt', but the file need not type-check as a whole.  A
--   'let' whose value is ill-typed is skipped so later bindings can
--   still answer.
typeAtExpr :: Text -> Position -> Expr Src Void -> Either String (Maybe Src, Expr Src Void)
typeAtExpr txt pos expr = typeAtExprWithContext txt emptyTypingContext pos expr

typeAtExprWithContext
    :: Text
    -> TypingContext Src
    -> Position
    -> Expr Src Void
    -> Either String (Maybe Src, Expr Src Void)
typeAtExprWithContext txt ctx pos expr = do
    (mSrc, quoted) <- typeAtExprWithContextBounded txt Nothing ctx pos expr
    case quoted of
        QuotedComplete typ -> return (mSrc, typ)
        QuotedCut -> Left "The impossible happened: quoting an unbounded type was cut short."

typeAtExprWithContextBounded
    :: Text
    -> Maybe Int
    -> TypingContext Src
    -> Position
    -> Expr Src Void
    -> Either String (Maybe Src, Quoted (Expr Src Void))
typeAtExprWithContextBounded txt mBudget ctx pos expr = do
  expr' <- case splitMultiLetSrc expr of
             Just e -> return e
             Nothing -> Left "The impossible happened: failed to split let\
                              \ blocks when preprocessing for typeAt'."
  first show $ typeAt' txt mBudget pos ctx expr'

-- The walk extends a 'TypingContext' as it enters a binder.  It does not
-- substitute or normalize the bound values.
typeAt'
    :: Text
    -> Maybe Int
    -> Position
    -> TypingContext Src
    -> Expr Src Void
    -> Either (TypeError Src Void) (Maybe Src, Quoted (Expr Src Void))
typeAt' txt mBudget pos ctx (Note src (Let (Binding { value = a }) _))
    | inside txt pos (getLetIdentifier src) = do
        typ <- inferType mBudget ctx a
        return (Just $ getLetIdentifier src, typ)

-- "..." in a lambda expression
typeAt' txt _mBudget pos _ctx (Note src (Lam _ FunctionBinding { functionBindingAnnotation = _A} _))
  | Just src' <- getLamIdentifier src
  , inside txt pos src' =
  return (Just src', QuotedComplete _A)

-- "..." in a forall expression
typeAt' txt _mBudget pos _ctx (Note src (Pi _ _ _A _))
  | Just src' <- getForallIdentifier src
  , inside txt pos src' =
  return (Just src', QuotedComplete _A)

typeAt' txt mBudget pos ctx (Note src (Let (Binding { variable = x, annotation = ann, value = a }) e))
  | coversAnn txt pos ann = typeAt' txt mBudget pos ctx (annotationExpr ann)
  | covers txt pos a = typeAt' txt mBudget pos ctx a
  | inside txt pos src = do
      let ctx' = extendLetLenient x a ann ctx
      typeAt' txt mBudget pos ctx' e

typeAt' txt mBudget pos ctx (Note src (Lam _ FunctionBinding { functionBindingVariable = x, functionBindingAnnotation = _A} b))
  | covers txt pos _A = typeAt' txt mBudget pos ctx _A
  | inside txt pos src = do
      ctx' <- extendBinder x _A ctx
      typeAt' txt mBudget pos ctx' b

typeAt' txt mBudget pos ctx (Note src (Pi _ x _A _B))
  | covers txt pos _A = typeAt' txt mBudget pos ctx _A
  | inside txt pos src = do
      ctx' <- extendBinder x _A ctx
      typeAt' txt mBudget pos ctx' _B

-- peel off a single Note constructor
typeAt' txt mBudget pos ctx (Note _ expr) = typeAt' txt mBudget pos ctx expr

-- catch-all
typeAt' txt mBudget pos ctx expr = do
  let subExprs = toListOf subExpressions expr
  case [ (src, e) | (Note src e) <- subExprs, inside txt pos src ] of
    [] -> do
        typ <- inferType mBudget ctx expr
        return (Nothing, typ)
    ((src, e) : _) ->
        typeAt' txt mBudget pos ctx (Note src e)

inferType
    :: Maybe Int
    -> TypingContext Src
    -> Expr Src Void
    -> Either (TypeError Src Void) (Quoted (Expr Src Void))
inferType Nothing ctx a =
    QuotedComplete <$> typeWithContext ctx a
inferType (Just budget) ctx a =
    typeWithContextBounded budget ctx a


-- | Find the smallest Note-wrapped expression at the given position.
exprAt :: Text -> Position -> Expr Src a -> Maybe (Expr Src a)
exprAt txt pos e = do e' <- splitMultiLetSrc e
                      exprAt' txt pos e'

exprAt' :: Text -> Position -> Expr Src a -> Maybe (Expr Src a)
exprAt' txt pos e@(Note _ expr) = exprAt txt pos expr <|> Just e
exprAt' txt pos expr =
  let subExprs = toListOf subExpressions expr
  in case [ (src, e) | (Note src e) <- subExprs, inside txt pos src ] of
    [] -> Nothing
    ((src,e) : _) -> exprAt' txt pos e <|> Just (Note src e)


-- | Find the smallest Src annotation containing the given position.
srcAt :: Text -> Position -> Expr Src a -> Maybe Src
srcAt txt pos expr = do Note src _ <- exprAt txt pos expr
                        return src


-- | Given a well-typed expression and a position find the let binder at that
--   position (if there is one) and return the type annotation to be inserted
--   (potentially replacing the existing one). If something goes wrong returns a
--   textual error message.
annotateLet :: Text -> Position -> WellTyped -> Either String (Src, Expr Src Void)
annotateLet txt pos expr = annotateLetExpr txt pos emptyTypingContext (fromWellTyped expr)

annotateLetExpr
    :: Text
    -> Position
    -> TypingContext Src
    -> Expr Src Void
    -> Either String (Src, Expr Src Void)
annotateLetExpr txt pos ctx expr = do
  expr' <- case splitMultiLetSrc expr of
             Just e -> return e
             Nothing -> Left "The impossible happened: failed to split let\
                              \ blocks when preprocessing for annotateLet'."
  annotateLet' txt pos ctx expr'


annotateLet' :: Text -> Position -> TypingContext Src -> Expr Src Void
             -> Either String (Src, Expr Src Void)
-- the input only contains singleton lets
annotateLet' txt pos ctx (Note src e@(Let (Binding { value = a }) _))
  | not $ any (inside txt pos) [ src' | Note src' _ <- toListOf subExpressions e ]
  = do _A <- first show $ typeWithContext ctx a
       srcAnnot <- case getLetAnnot src of
                     Just x -> return x
                     Nothing -> Left "The impossible happened: failed\
                                     \ to re-parse a Let expression."
       return (srcAnnot, _A)

annotateLet' txt pos ctx (Note src (Let (Binding { variable = x, annotation = ann, value = a }) e))
  | coversAnn txt pos ann = annotateLet' txt pos ctx (annotationExpr ann)
  | covers txt pos a = annotateLet' txt pos ctx a
  | inside txt pos src = do
      ctx' <- first show $ extendLet x a ctx
      annotateLet' txt pos ctx' e

annotateLet' txt pos ctx (Note src (Lam _ FunctionBinding{ functionBindingVariable = x, functionBindingAnnotation = _A } b))
  | covers txt pos _A = annotateLet' txt pos ctx _A
  | inside txt pos src = do
      ctx' <- first show $ extendBinder x _A ctx
      annotateLet' txt pos ctx' b

annotateLet' txt pos ctx (Note src (Pi _ x _A _B))
  | covers txt pos _A = annotateLet' txt pos ctx _A
  | inside txt pos src = do
      ctx' <- first show $ extendBinder x _A ctx
      annotateLet' txt pos ctx' _B

-- we need to unfold Notes to make progress
annotateLet' txt pos ctx (Note _ expr) =
  annotateLet' txt pos ctx expr

-- catch-all
annotateLet' txt pos ctx expr = do
  let subExprs = toListOf subExpressions expr
  case [ Note src e | (Note src e) <- subExprs, inside txt pos src ] of
    [e] -> annotateLet' txt pos ctx e
    _ -> Left "You weren't pointing at a let binder!"

-- | Expression and normalized type at this position.
--
--   Used when completing `(f x).` or `{ a = 1 }.`: the cursor sits on the
--   expression before the dot, inside a file that typechecks once that dot
--   is removed.  The expression is not normalized.  The type is, so a record
--   or union hidden by a type synonym still exposes its fields.
normalizedAt :: Text -> Position -> WellTyped -> Maybe (Expr Src Void, Expr Src Void)
normalizedAt txt pos expr = do
    expr' <- splitMultiLetSrc (fromWellTyped expr)
    either (const Nothing) Just (normalizedAt' txt pos emptyTypingContext expr')

normalizedAt' :: Text -> Position -> TypingContext Src -> Expr Src Void -> Either (TypeError Src Void) (Expr Src Void, Expr Src Void)
normalizedAt' txt pos ctx (Note src (Let (Binding { variable = x, annotation = ann, value = a }) e))
    | coversAnn txt pos ann = normalizedAt' txt pos ctx (annotationExpr ann)
    | covers txt pos a = normalizedAt' txt pos ctx a
    | inside txt pos src = do
        ctx' <- extendLet x a ctx
        normalizedAt' txt pos ctx' e
normalizedAt' txt pos ctx (Note src (Lam _ FunctionBinding { functionBindingVariable = x, functionBindingAnnotation = _A } b))
    | covers txt pos _A = normalizedAt' txt pos ctx _A
    | inside txt pos src = do
        ctx' <- extendBinder x _A ctx
        normalizedAt' txt pos ctx' b
normalizedAt' txt pos ctx (Note src (Pi _ x _A _B))
    | covers txt pos _A = normalizedAt' txt pos ctx _A
    | inside txt pos src = do
        ctx' <- extendBinder x _A ctx
        normalizedAt' txt pos ctx' _B
normalizedAt' txt pos ctx (Note _ expr) =
    normalizedAt' txt pos ctx expr
normalizedAt' txt pos ctx expr = do
    let subExprs = toListOf subExpressions expr
    case [ (src, e) | (Note src e) <- subExprs, inside txt pos src ] of
        [] -> do
            typ <- typeWithContext ctx expr
            return (expr, normalizeWithContext ctx typ)
        ((src, e) : _) ->
            normalizedAt' txt pos ctx (Note src e)

-- | Find a selected expression and the values of the let bindings that
--   enclose it.  Selecting @a + 1@ in @let a = 2 in a + 1@ returns that
--   selection unevaluated; 'normalizeScoped' produces the normal form.
--
--   'Nothing' means the selection matches no subexpression or an enclosing
--   binding does not typecheck.
scopedNormalize
    :: Text -> Position -> Text -> Expr Src Void -> Maybe (TypingContext Src, Expr Src Void)
scopedNormalize txt pos selected expr = do
    (binders, found) <- selectionScope txt pos selected expr
    ctx <- contextOf binders
    return (ctx, found)

-- | Normalize a selection found by 'scopedNormalize'.
--
--   'Nothing' for the budget quotes the whole normal form. A cut quote is
--   returned as 'QuotedCut'.
normalizeScoped
    :: Maybe Int
    -> TypingContext Src
    -> Expr Src Void
    -> Quoted (Expr Src Void)
normalizeScoped budget ctx found =
    case budget of
        Nothing ->
            QuotedComplete (normalizeWithContext ctx found)
        Just bytes ->
            normalizeWithContextBounded bytes ctx found

-- | A binder around some point of a document.
data Binder a
    = LetBinder Text (Maybe (Maybe Src, Expr Src a)) (Expr Src a)
    | FunctionBinder Text (Expr Src a)
    -- ^ A lambda or function type, with the type of its variable.

binderName :: Binder a -> Text
binderName (LetBinder name _ _) = name
binderName (FunctionBinder name _) = name

-- | The smallest subexpression containing @pos@ whose source text equals
--   @selected@ up to surrounding whitespace, and the binders around it,
--   outermost first.
selectionScope
    :: Text -> Position -> Text -> Expr Src a -> Maybe ([Binder a], Expr Src a)
selectionScope txt pos selected expr =
    splitMultiLetSrc expr >>= scopeAt txt isSelection pos
  where
    isSelection (Note src _) = Text.strip (srcText src) == Text.strip selected
    isSelection _ = False

-- | The @let@ whose binder is at @pos@, and the binders around it, outermost
--   first.
bindingScope :: Text -> Position -> Expr Src a -> Maybe ([Binder a], Expr Src a)
bindingScope txt pos expr =
    splitMultiLetSrc expr >>= scopeAt txt isBinding pos
  where
    isBinding (Note _ e@(Let _ _)) =
        not (any (covers txt pos) (toListOf subExpressions e))
    isBinding _ = False

-- | Walk towards @pos@ until @isTarget@ accepts a node.
scopeAt
    :: Text
    -> (Expr Src a -> Bool)
    -> Position
    -> Expr Src a
    -> Maybe ([Binder a], Expr Src a)
scopeAt txt isTarget pos = go
  where
    go expr
        | isTarget expr = Just ([], expr)
    go (Note src (Let (Binding { variable = x, annotation = ann, value = a }) e))
        | Just (_, typ) <- ann, covers txt pos typ = go typ
        | covers txt pos a = go a
        | inside txt pos src = under (LetBinder x ann a) <$> go e
    go (Note src (Lam _ FunctionBinding { functionBindingVariable = x, functionBindingAnnotation = _A } b))
        | covers txt pos _A = go _A
        | inside txt pos src = under (FunctionBinder x _A) <$> go b
    go (Note src (Pi _ x _A _B))
        | covers txt pos _A = go _A
        | inside txt pos src = under (FunctionBinder x _A) <$> go _B
    go (Note _ expr) =
        go expr
    go expr =
        case [ Note src e | (Note src e) <- toListOf subExpressions expr, inside txt pos src ] of
            (child : _) -> go child
            [] -> Nothing

    under binder (binders, found) = (binder : binders, found)

-- | The typing context inside @binders@.  'Nothing' when a function binder
--   does not have a type.
contextOf :: [Binder Void] -> Maybe (TypingContext Src)
contextOf = foldM bind emptyTypingContext
  where
    bind ctx (LetBinder x ann a) =
        Just (extendLetLenient x a ann ctx)
    bind ctx (FunctionBinder x _A) =
        either (const Nothing) Just (extendBinder x _A ctx)

-- | Whether @target@, found inside @binders@, needs an import that did not
--   resolve.  Such an import is still embedded in the expressions, so this
--   asks whether @target@ contains one, or refers to a binder whose type or
--   value does, directly or through other binders.
needsImport :: Eq a => [Binder a] -> Expr Src a -> Bool
needsImport binders = needs (foldl' classify [] binders)
  where
    -- Each entry says whether that binder needs an import, innermost first.
    classify scope binder =
        let parts = case binder of
                LetBinder _ ann a -> a : map snd (maybeToList ann)
                FunctionBinder _ _A -> [_A]
        in (binderName binder, any (needs scope) parts) : scope

    needs scope expr =
        not (null expr)
            || or
                [ freeIn (V name index) expr
                | (inner, (name, True)) <- zip [0 :: Int ..] scope
                , let index = length (filter ((== name) . fst) (take inner scope))
                ]

-- Make sure all lets in a multilet are annotated with their source information.
--
-- A resolved import is still wrapped in the source span of the import path.
-- That span is not a @let@ block, so 'getLetInner' cannot split it.  One such
-- node used to make this return 'Nothing' for the whole file.  Leave that
-- node in place and keep walking, so a binding in the importing file can
-- still be found.
splitMultiLetSrc :: Expr Src a -> Maybe (Expr Src a)
splitMultiLetSrc (Note src (Let b (Let b' e))) =
  case getLetInner src of
    Just src' ->
      splitMultiLetSrc (Note src (Let b (Note src' (Let b' e))))
    Nothing -> do
      inner <- subExpressions splitMultiLetSrc (Let b (Let b' e))
      return (Note src inner)
splitMultiLetSrc expr = subExpressions splitMultiLetSrc expr

-- | Whether @pos@, a character position, lies inside @src@.
inside :: Text -> Position -> Src -> Bool
inside txt pos src = left <= pos && pos < right
  where Range left right = exactRangeFromDhall txt src

covers :: Text -> Position -> Expr Src a -> Bool
covers txt pos (Note src _) = inside txt pos src
covers _ _ _ = False

coversAnn :: Text -> Position -> Maybe (Maybe Src, Expr Src a) -> Bool
coversAnn _ _ Nothing = False
coversAnn txt pos (Just (_, expr)) = covers txt pos expr

-- Bind a let even when the value is ill-typed: use the annotation if
-- present, otherwise keep the name in scope so later indices still count it.
extendLetLenient
    :: Text
    -> Expr Src Void
    -> Maybe (Maybe Src, Expr Src Void)
    -> TypingContext Src
    -> TypingContext Src
extendLetLenient x a ann ctx =
    case extendLet x a ctx of
        Right ctx' -> ctx'
        Left _ ->
            case ann of
                Just (_, typ) ->
                    case extendBinder x typ ctx of
                        Right ctx' -> ctx'
                        Left _ -> extendSlot x ctx
                Nothing -> extendSlot x ctx

-- | Whether @target@ refers to a binder whose value could not be typed and
--   has no annotation to stand in for it.
needsUnavailable :: [Binder Void] -> Expr Src Void -> Bool
needsUnavailable binders target =
    or
        [ freeIn (V name index) target
        | (inner, LetBinder name ann value) <- zip [0 :: Int ..] innermost
        , Left _ <- [extendLet name value emptyTypingContext]
        , Nothing <- [ann]
        , let index = length (filter ((== name) . binderName) (take inner innermost))
        ]
  where
    innermost = reverse binders

annotationExpr :: Maybe (Maybe Src, Expr Src Void) -> Expr Src Void
annotationExpr (Just (_, expr)) = expr
annotationExpr Nothing = Const Type
