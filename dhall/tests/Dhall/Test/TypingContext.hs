{-# LANGUAGE OverloadedStrings #-}

module Dhall.Test.TypingContext where

import Control.Monad.Trans.State.Strict (evalStateT, runStateT)
import Data.Text (Text)
import Dhall.Core
    ( Chunks (..)
    , Const (..)
    , Expr (..)
    , Var (..)
    , judgmentallyEqual
    , makeBinding
    , wrapInLets
    )
import Test.Tasty.HUnit ((@?=))
import Data.Void (Void)
import Dhall.TypeCheck
    ( Quoted (..)
    , TypeError
    , TypingContext
    , absurd
    , emptyTypingContext
    , evaluateAlreadyChecked
    , extendBinder
    , extendCheckedBinding
    , extendLet
    , bindAlreadyChecked
    , extendAlreadyChecked
    , normalizeWithContext
    , normalizeWithContextBounded
    , quoteCheckedValue
    , quoteCheckedValueBounded
    , typeWith
    , typeWithA
    , typeWithContext
    , typeWithContextBounded
    , typeWithImports
    , typeWithImportsBounded
    , typeWithImportsContext
    )
import Lens.Micro (toListOf)

import qualified Data.Map
import qualified Data.Text
import qualified Dhall.Context
import qualified Dhall.Core       as Core
import qualified Dhall.Import     as Import
import qualified Dhall.Parser     as Parser
import qualified Test.Tasty       as Tasty
import qualified Test.Tasty.HUnit as Tasty.HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup "TypingContext"
        [ Tasty.HUnit.testCase "extendLet agrees with wrapInLets" letAgreement
        , Tasty.HUnit.testCase "shadowed lets agree with wrapInLets" shadowAgreement
        , Tasty.HUnit.testCase "extendBinder agrees with typeWith" binderAgreement
        , Tasty.HUnit.testCase "extendAlreadyChecked agrees with extendLet" alreadyCheckedAgreement
        , Tasty.HUnit.testCase "bindAlreadyChecked agrees with normalizeWithContext" alreadyCheckedQuote
        , Tasty.HUnit.testCase "extendLet rejects an ill-typed value" illTypedLet
        , Tasty.HUnit.testCase "open dependent binder types quote in context names" openDependentQuote
        , Tasty.HUnit.testCase "shadowed neutral binders keep the inner index" shadowedNeutralQuote
        , Tasty.HUnit.testCase "typeWith quotes dependent context binders" typeWithDependentQuote
        , Tasty.HUnit.testCase "bounded context quoting uses context names" boundedDependentQuote
        , Tasty.HUnit.testCase "a quote cutoff does not hide type errors" cutoffStillChecksTypes
        , Tasty.HUnit.testCase "infer App checks an unused argument" unusedArgumentStillChecked
        , Tasty.HUnit.testCase "dependent and non-dependent applications under repeated names" repeatedBinderApplications
        , Tasty.HUnit.testCase "typeWithA quotes dependent context binders" typeWithADependentQuote
        , Tasty.HUnit.testCase "typeWithImports quotes dependent context binders" typeWithImportsDependentQuote
        , Tasty.HUnit.testCase "typeWithImportsBounded quotes dependent context binders" typeWithImportsBoundedDependentQuote
        , Tasty.HUnit.testCase "typeWithImportsContext quotes dependent context binders" typeWithImportsContextDependentQuote
        , Tasty.HUnit.testCase "typeWithImportsContext applies a coerced closure beside a live import" typeWithImportsContextLiveClosure
        , Tasty.HUnit.testCase "dhall type path quotes a starting-context binder with a non-negative index" loadedContextBinderQuote
        , Tasty.HUnit.testCase "checked bindings quote without evaluating again" checkedBindingQuote
        ]

letAgreement :: Tasty.HUnit.Assertion
letAgreement =
    assertSameType
        (must (extendLet "x" one emptyTypingContext))
        (NaturalPlus (var "x" 0) one)
        [makeBinding "x" one]

shadowAgreement :: Tasty.HUnit.Assertion
shadowAgreement =
    let ctx =
            must
                ( do
                    ctx1 <- extendLet "x" one emptyTypingContext
                    extendLet "x" yes ctx1
                )
        body = BoolIf (var "x" 0) (var "x" 1) (NaturalLit 0)
     in assertSameType ctx body [makeBinding "x" one, makeBinding "x" yes]

binderAgreement :: Tasty.HUnit.Assertion
binderAgreement = do
    let body = App List (var "a" 0)
        ctx = must (extendBinder "a" (Const Type) emptyTypingContext)
    fromContext <- mustIO (typeWithContext ctx body)
    fromTypeWith <-
        mustIO
            (typeWith (Dhall.Context.insert "a" (Const Type) Dhall.Context.empty) body)
    assertTypes fromContext fromTypeWith

alreadyCheckedAgreement :: Tasty.HUnit.Assertion
alreadyCheckedAgreement = do
    let typ = must (typeWith Dhall.Context.empty one)
        ctx = extendAlreadyChecked "x" (Core.denote typ) (Core.denote one) emptyTypingContext
    fromChecked <- mustIO (typeWithContext ctx (var "x" 0))
    fromLet <-
        mustIO (extendLet "x" one emptyTypingContext >>= flip typeWithContext (var "x" 0))
    assertTypes fromChecked fromLet

alreadyCheckedQuote :: Tasty.HUnit.Assertion
alreadyCheckedQuote = do
    let typ = must (typeWith Dhall.Context.empty one)
        (ctx, quoted) = bindAlreadyChecked "x" typ (NaturalPlus one one) emptyTypingContext
        expected = normalizeWithContext emptyTypingContext (NaturalPlus one one)
    fromChecked <- mustIO (typeWithContext ctx (var "x" 0))
    fromLet <-
        mustIO (extendLet "x" (NaturalPlus one one) emptyTypingContext >>= flip typeWithContext (var "x" 0))
    assertTypes fromChecked fromLet
    assertTypes quoted expected

illTypedLet :: Tasty.HUnit.Assertion
illTypedLet =
    case extendLet "x" (NaturalPlus one (BoolLit True)) emptyTypingContext of
        Left _ -> return ()
        Right _ -> Tasty.HUnit.assertFailure "ill-typed let was accepted"

-- | @A : Type@, then @x : A@. The inferred type of @x@ must mention @A@
-- with a non-negative index.
openDependentQuote :: Tasty.HUnit.Assertion
openDependentQuote = do
    let ctx =
            must
                ( do
                    ctxA <- extendBinder "A" (Const Type) emptyTypingContext
                    extendBinder "x" (var "A" 0) ctxA
                )
    inferred <- mustIO (typeWithContext ctx (var "x" 0))
    inferred @?= var "A" 0
    Tasty.HUnit.assertBool
        "quoted type must not contain a negative index"
        (nonNegativeIndices inferred)

shadowedNeutralQuote :: Tasty.HUnit.Assertion
shadowedNeutralQuote = do
    let ctx =
            must
                ( do
                    ctx1 <- extendBinder "A" (Const Type) emptyTypingContext
                    ctx2 <- extendBinder "A" (Const Type) ctx1
                    extendBinder "x" (var "A" 0) ctx2
                )
    inferred <- mustIO (typeWithContext ctx (var "x" 0))
    inferred @?= var "A" 0
    outer <- mustIO (typeWithContext ctx (var "A" 1))
    outer @?= Const Type
    let ctxY = must (extendBinder "y" (var "A" 1) ctx)
    -- Named indices count only the name A, so the outer binder stays
    -- A with index 1 after y is added. The inner binder is A with index 0.
    inferredY <- mustIO (typeWithContext ctxY (var "y" 0))
    inferredY @?= var "A" 1
    Tasty.HUnit.assertBool
        "quoted type of the outer binder must not contain a negative index"
        (nonNegativeIndices inferredY)

typeWithDependentQuote :: Tasty.HUnit.Assertion
typeWithDependentQuote = do
    let context =
            Dhall.Context.insert
                "x"
                (var "A" 0)
                (Dhall.Context.insert "A" (Const Type) Dhall.Context.empty)
    inferred <- mustIO (typeWith context (var "x" 0))
    inferred @?= var "A" 0

boundedDependentQuote :: Tasty.HUnit.Assertion
boundedDependentQuote = do
    let ctx =
            must
                ( do
                    ctxA <- extendBinder "A" (Const Type) emptyTypingContext
                    extendBinder "x" (var "A" 0) ctxA
                )
    inferred <- mustIO (typeWithContextBounded 1000 ctx (var "x" 0))
    inferred @?= QuotedComplete (var "A" 0)
    cut <- mustIO (typeWithContextBounded 0 ctx (var "x" 0))
    cut @?= QuotedCut
    normalizeWithContextBounded 1000 ctx (var "x" 0)
        @?= QuotedComplete (var "x" 0 :: Expr () Void)
    normalizeWithContextBounded 0 ctx (var "x" 0)
        @?= (QuotedCut :: Quoted (Expr () Void))

cutoffStillChecksTypes :: Tasty.HUnit.Assertion
cutoffStillChecksTypes =
    case typeWithContextBounded 0 dependentContext (var "unbound" 0) of
        Left _ -> return ()
        Right _ -> Tasty.HUnit.assertFailure "a zero quote budget hid an unbound variable"

unusedArgumentStillChecked :: Tasty.HUnit.Assertion
unusedArgumentStillChecked =
    case typeWith Dhall.Context.empty unusedArg of
        Left _ -> return ()
        Right inferred ->
            Tasty.HUnit.assertFailure
                ("ill-typed unused argument was accepted: " <> show (Core.pretty inferred))
  where
    unusedArg =
        App
            (Lam mempty (Core.makeFunctionBinding "_" Natural) (BoolLit True))
            (TextLit (Chunks [] "oops"))

repeatedBinderApplications :: Tasty.HUnit.Assertion
repeatedBinderApplications = do
    nonDependent <-
        mustIO
            ( typeWith
                Dhall.Context.empty
                ( App
                    ( App
                        ( Lam mempty (Core.makeFunctionBinding "x" Natural)
                            ( Lam mempty (Core.makeFunctionBinding "x" Natural)
                                (var "x" 0)
                            )
                        )
                        one
                    )
                    (NaturalLit 2)
                )
            )
    nonDependent @?= Natural
    dependent <-
        mustIO
            ( typeWith
                Dhall.Context.empty
                ( App
                    ( App
                        ( Lam mempty (Core.makeFunctionBinding "A" (Const Type))
                            ( Lam mempty (Core.makeFunctionBinding "x" (var "A" 0))
                                (var "x" 0)
                            )
                        )
                        Natural
                    )
                    one
                )
            )
    dependent @?= Natural
    repeatedDependent <-
        mustIO
            ( typeWith
                Dhall.Context.empty
                ( Lam mempty (Core.makeFunctionBinding "x" (Const Type))
                    ( Lam mempty (Core.makeFunctionBinding "x" (var "x" 0))
                        (var "x" 0)
                    )
                )
            )
    repeatedDependent
        @?= Pi
            mempty
            "x"
            (Const Type)
            (Pi mempty "x" (var "x" 0) (var "x" 1))
    Tasty.HUnit.assertBool
        "repeated dependent binders must quote with non-negative indices"
        (nonNegativeIndices repeatedDependent)
    let normalized =
            Core.normalize
                ( App
                    ( App
                        ( Lam mempty (Core.makeFunctionBinding "A" (Const Type))
                            ( Lam mempty (Core.makeFunctionBinding "x" (var "A" 0))
                                (var "x" 0)
                            )
                        )
                        Natural
                    )
                    one
                ) :: Expr () Void
    normalized @?= one

nonNegativeIndices :: Expr s a -> Bool
nonNegativeIndices expression =
    nonNegativeHere expression
        && all nonNegativeIndices (toListOf Core.subExpressions expression)
  where
    nonNegativeHere (Var (V _ n)) = n >= 0
    nonNegativeHere _ = True

dependentContext :: TypingContext ()
dependentContext =
    must
        ( do
            ctxA <- extendBinder "A" (Const Type) emptyTypingContext
            extendBinder "x" (var "A" 0) ctxA
        )

dependentSyntaxContext :: Dhall.Context.Context (Expr () Void)
dependentSyntaxContext =
    Dhall.Context.insert
        "x"
        (var "A" 0)
        (Dhall.Context.insert "A" (Const Type) Dhall.Context.empty)

typeWithADependentQuote :: Tasty.HUnit.Assertion
typeWithADependentQuote = do
    inferred <- mustIO (typeWithA absurd dependentSyntaxContext (var "x" 0))
    inferred @?= var "A" 0

typeWithImportsDependentQuote :: Tasty.HUnit.Assertion
typeWithImportsDependentQuote = do
    inferred <-
        mustIO
            ( typeWithImports
                absurd
                Data.Map.empty
                dependentSyntaxContext
                (var "x" 0)
            )
    inferred @?= var "A" 0

typeWithImportsBoundedDependentQuote :: Tasty.HUnit.Assertion
typeWithImportsBoundedDependentQuote = do
    let check budget =
            typeWithImportsBounded
                budget
                absurd
                Data.Map.empty
                dependentSyntaxContext
                (var "x" 0)
    inferred <- mustIO (check 1000)
    inferred @?= QuotedComplete (var "A" 0)
    cut <- mustIO (check 0)
    cut @?= QuotedCut

typeWithImportsContextDependentQuote :: Tasty.HUnit.Assertion
typeWithImportsContextDependentQuote = do
    inferred <-
        mustIO
            ( typeWithImportsContext
                absurd
                Data.Map.empty
                dependentContext
                (var "x" 0)
            )
    inferred @?= var "A" 0

-- | Rebuilding the context re-evaluates stored closures at the fragment's
-- embed type. A let-bound function in the context must still apply, and a
-- live import beside that application must type-check. Quoting still uses
-- the context names.
typeWithImportsContextLiveClosure :: Tasty.HUnit.Assertion
typeWithImportsContextLiveClosure = do
    ctx <-
        mustIO
            ( do
                ctxA <- extendBinder "A" (Const Type) emptyTypingContext
                ctxX <- extendBinder "x" (var "A" 0) ctxA
                extendLet
                    "succ"
                    ( Lam
                        mempty
                        (Core.makeFunctionBinding "n" Natural)
                        (NaturalPlus (var "n" 0) one)
                    )
                    ctxX
            )
    let typer :: Text -> Expr s Text
        typer _ = Natural
        semantics :: Data.Map.Map Text (Expr Void Text)
        semantics = Data.Map.singleton "imp" (NaturalLit 1)
        applied :: Expr () Text
        applied = App (var "succ" 0) (Embed "imp")
    appliedType <-
        case typeWithImportsContext typer semantics ctx applied of
            Right inferred ->
                return inferred
            Left err ->
                Tasty.HUnit.assertFailure (show err)
    appliedType @?= Natural
    quoted <-
        case typeWithImportsContext typer semantics ctx (var "x" 0) of
            Right inferred ->
                return inferred
            Left err ->
                Tasty.HUnit.assertFailure (show err)
    quoted @?= (var "A" 0 :: Expr () Text)
    Tasty.HUnit.assertBool
        "quoted context binder must use a non-negative index"
        (nonNegativeIndices quoted)

-- | @dhall type@ infers through 'Import.typecheckLoaded'. A later type of a
-- starting-context binder must print @A@, with a non-negative index.
loadedContextBinderQuote :: Tasty.HUnit.Assertion
loadedContextBinderQuote = do
    parsed <-
        case Parser.exprFromText "context-binder" "x\n" of
            Right expression ->
                return expression
            Left err ->
                Tasty.HUnit.assertFailure (show err)
    let starting =
            Dhall.Context.insert
                "x"
                (var "A" 0)
                (Dhall.Context.insert "A" (Const Type) Dhall.Context.empty)
        status =
            (Import.emptyStatus ".")
                { Import._startingContext = starting
                , Import._semanticCacheMode = Import.IgnoreSemanticCache
                }
    (resolved, status') <- runStateT (Import.loadWith parsed) status
    inferred <- evalStateT (Import.typecheckLoaded parsed resolved) status'
    case inferred of
        Left err ->
            Tasty.HUnit.assertFailure (show err)
        Right typ -> do
            let printed = Core.pretty typ
            Tasty.HUnit.assertBool
                ( "printed type should be A, got "
                    <> Data.Text.unpack printed
                )
                (printed == "A")
            Tasty.HUnit.assertBool
                "quoted type must use a non-negative index"
                (nonNegativeIndices typ)
            Core.denote typ @?= (var "A" 0 :: Expr () Void)
    let check budget = do
            checked <-
                evalStateT (Import.typecheckLoadedBounded budget parsed resolved) status'
            either (Tasty.HUnit.assertFailure . show) return checked
    uncapped <- check Nothing
    uncapped @?= QuotedComplete (var "A" 0)
    cut <- check (Just 0)
    cut @?= QuotedCut
    compositional <- evalStateT
        (Import.typecheckWithAlreadyCheckedImportsBounded (Just 0) starting parsed)
        status'
    case compositional of
        Just (Right QuotedCut) -> return ()
        _ -> Tasty.HUnit.assertFailure "a compositional cutoff must not request the inlined fallback"

checkedBindingQuote :: Tasty.HUnit.Assertion
checkedBindingQuote = do
    let typ = must (typeWith Dhall.Context.empty one)
        checked = evaluateAlreadyChecked emptyTypingContext typ (NaturalPlus one one)
        ctx = extendCheckedBinding "x" checked emptyTypingContext
        quoted :: Expr () Void
        quoted = quoteCheckedValue emptyTypingContext checked
    quoted @?= NaturalLit 2
    quoteCheckedValueBounded 1000 emptyTypingContext checked
        @?= QuotedComplete quoted
    quoteCheckedValueBounded 0 emptyTypingContext checked
        @?= (QuotedCut :: Quoted (Expr () Void))
    fromChecked <- mustIO (typeWithContext ctx (var "x" 0))
    fromChecked @?= Natural

assertSameType
    :: TypingContext ()
    -> Expr () Void
    -> [Core.Binding () Void]
    -> Tasty.HUnit.Assertion
assertSameType ctx body bindings = do
    fromContext <- mustIO (typeWithContext ctx body)
    fromLets <- mustIO (typeWith Dhall.Context.empty (wrapInLets bindings body))
    assertTypes fromContext fromLets

assertTypes :: Expr () Void -> Expr () Void -> Tasty.HUnit.Assertion
assertTypes got expected =
    Tasty.HUnit.assertBool
        (show (Core.pretty got) <> " /= " <> show (Core.pretty expected))
        (judgmentallyEqual got expected)

must :: Either (TypeError () Void) a -> a
must (Right x) = x
must (Left err) = error (show err)

mustIO :: Either (TypeError () Void) a -> IO a
mustIO (Right x) = return x
mustIO (Left err) = Tasty.HUnit.assertFailure (show err)

one :: Expr () Void
one = NaturalLit 1

yes :: Expr () Void
yes = BoolLit True

var :: Text -> Int -> Expr s a
var name index = Var (V name index)
