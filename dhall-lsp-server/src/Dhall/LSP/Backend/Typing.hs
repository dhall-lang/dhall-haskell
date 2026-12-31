module Dhall.LSP.Backend.Typing
    ( annotateLet
    , annotateLetExpr
    , exprAt
    , normalizedAt
    , normalizeScoped
    , scopedNormalize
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
    , normalizeWithContext
    , normalizeWithContextBounded
    , typeWithContext
    , typeWithContextBounded
    )

import Control.Applicative ((<|>))
import Control.Lens        (toListOf)
import Data.Bifunctor      (first)
import Data.Text           (Text)
import Data.Void           (Void)

import qualified Data.Text as Text

import Dhall.LSP.Backend.Dhall       (WellTyped, fromWellTyped)
import Dhall.LSP.Backend.Diagnostics (Position, Range (..), rangeFromDhall)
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
typeAt :: Position -> WellTyped -> Either String (Maybe Src, Expr Src Void)
typeAt pos expr = typeAtExpr pos (fromWellTyped expr)

-- | Like 'typeAt', but the file need not type-check as a whole.  A
--   'let' whose value is ill-typed is skipped so later bindings can
--   still answer.
typeAtExpr :: Position -> Expr Src Void -> Either String (Maybe Src, Expr Src Void)
typeAtExpr pos expr = typeAtExprWithContext emptyTypingContext pos expr

typeAtExprWithContext
    :: TypingContext Src
    -> Position
    -> Expr Src Void
    -> Either String (Maybe Src, Expr Src Void)
typeAtExprWithContext ctx pos expr = do
    (mSrc, quoted) <- typeAtExprWithContextBounded Nothing ctx pos expr
    case quoted of
        QuotedComplete typ -> return (mSrc, typ)
        QuotedCut -> Left "The impossible happened: quoting an unbounded type was cut short."

typeAtExprWithContextBounded
    :: Maybe Int
    -> TypingContext Src
    -> Position
    -> Expr Src Void
    -> Either String (Maybe Src, Quoted (Expr Src Void))
typeAtExprWithContextBounded mBudget ctx pos expr = do
  expr' <- case splitMultiLetSrc expr of
             Just e -> return e
             Nothing -> Left "The impossible happened: failed to split let\
                              \ blocks when preprocessing for typeAt'."
  first show $ typeAt' mBudget pos ctx expr'

-- The walk extends a 'TypingContext' as it enters a binder.  It does not
-- substitute or normalize the bound values.
typeAt'
    :: Maybe Int
    -> Position
    -> TypingContext Src
    -> Expr Src Void
    -> Either (TypeError Src Void) (Maybe Src, Quoted (Expr Src Void))
typeAt' mBudget pos ctx (Note src (Let (Binding { value = a }) _))
    | pos `inside` getLetIdentifier src = do
        typ <- inferType mBudget ctx a
        return (Just $ getLetIdentifier src, typ)

-- "..." in a lambda expression
typeAt' _mBudget pos _ctx (Note src (Lam _ FunctionBinding { functionBindingAnnotation = _A} _))
  | Just src' <- getLamIdentifier src
  , pos `inside` src' =
  return (Just src', QuotedComplete _A)

-- "..." in a forall expression
typeAt' _mBudget pos _ctx (Note src (Pi _ _ _A _))
  | Just src' <- getForallIdentifier src
  , pos `inside` src' =
  return (Just src', QuotedComplete _A)

typeAt' mBudget pos ctx (Note src (Let (Binding { variable = x, annotation = ann, value = a }) e))
  | coversAnn pos ann = typeAt' mBudget pos ctx (annotationExpr ann)
  | covers pos a = typeAt' mBudget pos ctx a
  | pos `inside` src = do
      let ctx' = extendLetLenient x a ann ctx
      typeAt' mBudget pos ctx' e

typeAt' mBudget pos ctx (Note src (Lam _ FunctionBinding { functionBindingVariable = x, functionBindingAnnotation = _A} b))
  | covers pos _A = typeAt' mBudget pos ctx _A
  | pos `inside` src = do
      ctx' <- extendBinder x _A ctx
      typeAt' mBudget pos ctx' b

typeAt' mBudget pos ctx (Note src (Pi _ x _A _B))
  | covers pos _A = typeAt' mBudget pos ctx _A
  | pos `inside` src = do
      ctx' <- extendBinder x _A ctx
      typeAt' mBudget pos ctx' _B

-- peel off a single Note constructor
typeAt' mBudget pos ctx (Note _ expr) = typeAt' mBudget pos ctx expr

-- catch-all
typeAt' mBudget pos ctx expr = do
  let subExprs = toListOf subExpressions expr
  case [ (src, e) | (Note src e) <- subExprs, pos `inside` src ] of
    [] -> do
        typ <- inferType mBudget ctx expr
        return (Nothing, typ)
    ((src, e) : _) ->
        typeAt' mBudget pos ctx (Note src e)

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
exprAt :: Position -> Expr Src a -> Maybe (Expr Src a)
exprAt pos e = do e' <- splitMultiLetSrc e
                  exprAt' pos e'

exprAt' :: Position -> Expr Src a -> Maybe (Expr Src a)
exprAt' pos e@(Note _ expr) = exprAt pos expr <|> Just e
exprAt' pos expr =
  let subExprs = toListOf subExpressions expr
  in case [ (src, e) | (Note src e) <- subExprs, pos `inside` src ] of
    [] -> Nothing
    ((src,e) : _) -> exprAt' pos e <|> Just (Note src e)


-- | Find the smallest Src annotation containing the given position.
srcAt :: Position -> Expr Src a -> Maybe Src
srcAt pos expr = do Note src _ <- exprAt pos expr
                    return src


-- | Given a well-typed expression and a position find the let binder at that
--   position (if there is one) and return the type annotation to be inserted
--   (potentially replacing the existing one). If something goes wrong returns a
--   textual error message.
annotateLet :: Position -> WellTyped -> Either String (Src, Expr Src Void)
annotateLet pos expr = annotateLetExpr pos emptyTypingContext (fromWellTyped expr)

annotateLetExpr
    :: Position
    -> TypingContext Src
    -> Expr Src Void
    -> Either String (Src, Expr Src Void)
annotateLetExpr pos ctx expr = do
  expr' <- case splitMultiLetSrc expr of
             Just e -> return e
             Nothing -> Left "The impossible happened: failed to split let\
                              \ blocks when preprocessing for annotateLet'."
  annotateLet' pos ctx expr'


annotateLet' :: Position -> TypingContext Src -> Expr Src Void
             -> Either String (Src, Expr Src Void)
-- the input only contains singleton lets
annotateLet' pos ctx (Note src e@(Let (Binding { value = a }) _))
  | not $ any (pos `inside`) [ src' | Note src' _ <- toListOf subExpressions e ]
  = do _A <- first show $ typeWithContext ctx a
       srcAnnot <- case getLetAnnot src of
                     Just x -> return x
                     Nothing -> Left "The impossible happened: failed\
                                     \ to re-parse a Let expression."
       return (srcAnnot, _A)

annotateLet' pos ctx (Note src (Let (Binding { variable = x, annotation = ann, value = a }) e))
  | coversAnn pos ann = annotateLet' pos ctx (annotationExpr ann)
  | covers pos a = annotateLet' pos ctx a
  | pos `inside` src = do
      ctx' <- first show $ extendLet x a ctx
      annotateLet' pos ctx' e

annotateLet' pos ctx (Note src (Lam _ FunctionBinding{ functionBindingVariable = x, functionBindingAnnotation = _A } b))
  | covers pos _A = annotateLet' pos ctx _A
  | pos `inside` src = do
      ctx' <- first show $ extendBinder x _A ctx
      annotateLet' pos ctx' b

annotateLet' pos ctx (Note src (Pi _ x _A _B))
  | covers pos _A = annotateLet' pos ctx _A
  | pos `inside` src = do
      ctx' <- first show $ extendBinder x _A ctx
      annotateLet' pos ctx' _B

-- we need to unfold Notes to make progress
annotateLet' pos ctx (Note _ expr) =
  annotateLet' pos ctx expr

-- catch-all
annotateLet' pos ctx expr = do
  let subExprs = toListOf subExpressions expr
  case [ Note src e | (Note src e) <- subExprs, pos `inside` src ] of
    [e] -> annotateLet' pos ctx e
    _ -> Left "You weren't pointing at a let binder!"

-- | Expression and normalized type at this position.
--
--   Used when completing `(f x).` or `{ a = 1 }.`: the cursor sits on the
--   expression before the dot, inside a file that typechecks once that dot
--   is removed.  The expression is not normalized.  The type is, so a record
--   or union hidden by a type synonym still exposes its fields.
normalizedAt :: Position -> WellTyped -> Maybe (Expr Src Void, Expr Src Void)
normalizedAt pos expr = do
    expr' <- splitMultiLetSrc (fromWellTyped expr)
    either (const Nothing) Just (normalizedAt' pos emptyTypingContext expr')

normalizedAt' :: Position -> TypingContext Src -> Expr Src Void -> Either (TypeError Src Void) (Expr Src Void, Expr Src Void)
normalizedAt' pos ctx (Note src (Let (Binding { variable = x, annotation = ann, value = a }) e))
    | coversAnn pos ann = normalizedAt' pos ctx (annotationExpr ann)
    | covers pos a = normalizedAt' pos ctx a
    | pos `inside` src = do
        ctx' <- extendLet x a ctx
        normalizedAt' pos ctx' e
normalizedAt' pos ctx (Note src (Lam _ FunctionBinding { functionBindingVariable = x, functionBindingAnnotation = _A } b))
    | covers pos _A = normalizedAt' pos ctx _A
    | pos `inside` src = do
        ctx' <- extendBinder x _A ctx
        normalizedAt' pos ctx' b
normalizedAt' pos ctx (Note src (Pi _ x _A _B))
    | covers pos _A = normalizedAt' pos ctx _A
    | pos `inside` src = do
        ctx' <- extendBinder x _A ctx
        normalizedAt' pos ctx' _B
normalizedAt' pos ctx (Note _ expr) =
    normalizedAt' pos ctx expr
normalizedAt' pos ctx expr = do
    let subExprs = toListOf subExpressions expr
    case [ (src, e) | (Note src e) <- subExprs, pos `inside` src ] of
        [] -> do
            typ <- typeWithContext ctx expr
            return (expr, normalizeWithContext ctx typ)
        ((src, e) : _) ->
            normalizedAt' pos ctx (Note src e)

-- | Find a selected expression and the values of the let bindings that
--   enclose it.  Selecting @a + 1@ in @let a = 2 in a + 1@ returns that
--   selection unevaluated; 'normalizeScoped' produces the normal form.
--
--   The selection is identified by the smallest subexpression containing
--   @pos@ whose source text equals @selected@ up to surrounding whitespace.
--   'Nothing' means the selection matches no subexpression or an enclosing
--   binding does not typecheck.
scopedNormalize
    :: Position -> Text -> Expr Src Void -> Maybe (TypingContext Src, Expr Src Void)
scopedNormalize pos selected expr = do
    expr' <- splitMultiLetSrc expr
    scopedAt pos selected emptyTypingContext expr'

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

scopedAt
    :: Position
    -> Text
    -> TypingContext Src
    -> Expr Src Void
    -> Maybe (TypingContext Src, Expr Src Void)
scopedAt _ selected ctx expr@(Note src _)
    | Text.strip (srcText src) == Text.strip selected =
        Just (ctx, expr)
scopedAt pos selected ctx (Note src (Let (Binding { variable = x, annotation = ann, value = a }) e))
    | coversAnn pos ann = scopedAt pos selected ctx (annotationExpr ann)
    | covers pos a = scopedAt pos selected ctx a
    | pos `inside` src =
        scopedAt pos selected (extendLetLenient x a ann ctx) e
scopedAt pos selected ctx (Note src (Lam _ FunctionBinding { functionBindingVariable = x, functionBindingAnnotation = _A } b))
    | covers pos _A = scopedAt pos selected ctx _A
    | pos `inside` src = do
        ctx' <- either (const Nothing) Just (extendBinder x _A ctx)
        scopedAt pos selected ctx' b
scopedAt pos selected ctx (Note src (Pi _ x _A _B))
    | covers pos _A = scopedAt pos selected ctx _A
    | pos `inside` src = do
        ctx' <- either (const Nothing) Just (extendBinder x _A ctx)
        scopedAt pos selected ctx' _B
scopedAt pos selected ctx (Note _ expr) =
    scopedAt pos selected ctx expr
scopedAt pos selected ctx expr =
    case [ Note src e | (Note src e) <- toListOf subExpressions expr, pos `inside` src ] of
        (child : _) ->
            scopedAt pos selected ctx child
        [] ->
            Nothing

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

-- Check if range lies completely inside a given subexpression.
-- This version takes trailing whitespace into account
-- (c.f. `sanitiseRange` from Backend.Diangostics).
inside :: Position -> Src -> Bool
inside pos src = left <= pos && pos < right
  where Range left right = rangeFromDhall src

covers :: Position -> Expr Src a -> Bool
covers pos (Note src _) = pos `inside` src
covers _ _ = False

coversAnn :: Position -> Maybe (Maybe Src, Expr Src a) -> Bool
coversAnn _ Nothing = False
coversAnn pos (Just (_, expr)) = covers pos expr

-- Bind a let even when the value is ill-typed: use the annotation if
-- present, otherwise skip the binding so later names still resolve.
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
                        Left _ -> ctx
                Nothing -> ctx

annotationExpr :: Maybe (Maybe Src, Expr Src Void) -> Expr Src Void
annotationExpr (Just (_, expr)) = expr
annotationExpr Nothing = Const Type
