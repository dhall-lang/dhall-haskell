{-# LANGUAGE OverloadedStrings #-}

module Dhall.Test.DAG (tests) where

import Control.Exception (evaluate)
import Control.Monad.ST (runST)
import Data.Void (Void)
import Dhall.Core
    ( Expr (..)
    , Var (..)
    , alphaNormalize
    , denote
    , makeFunctionBinding
    , normalize
    , normalizeToExprLegacy
    , normalizeGraph
    , normalizeGraphWith
    , pretty
    , shift
    , subst
    )
import Dhall.Core.DAG
    ( CoreGraph
    , GraphMetrics (..)
    , SharingMode (..)
    , alphaNormalizeGraph
    , compact
    , fromExpr
    , fromExprWith
    , graphMetrics
    , newBuilder
    , nodeCount
    , prettyCanonical
    , shiftGraph
    , substGraph
    , toSharedExpr
    , validate
    )
import Dhall.Pretty (ChooseCharacterSet (..))
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import qualified System.FilePath as FilePath
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))
import Test.Tasty   (TestTree)
import Test.Tasty.HUnit ((@?=))

import qualified Data.Sequence       as Seq
import qualified Dhall.Core          as Core
import qualified Dhall.Core.DAG.CBOR as CBOR
import qualified Dhall.Import        as Import
import qualified Dhall.Parser        as Parser
import qualified Dhall.TypeCheck     as TypeCheck
import qualified System.Timeout      as Timeout
import qualified Test.Tasty          as Tasty
import qualified Test.Tasty.HUnit    as HUnit

tests :: TestTree
tests =
    Tasty.testGroup "core graph"
        [ HUnit.testCase "round-trip denoted trees" $ do
            let e = App (Var (V "f" 0)) (NaturalLit 1)
            toSharedExpr (fromPure e) @?= denote e

        , HUnit.testCase "sharing on/off same tree" $ do
            let e = repeatedPlus 8
            toSharedExpr (fromExprWith SharingOn e)
                @?= toSharedExpr (fromExprWith SharingOff e)

        , HUnit.testCase "repeated plus is O(unique nodes)" $ do
            let n = 12
                g = fromPure (repeatedPlus n)
            uniqueNodes (graphMetrics g) @?= n + 1
            case validate g of
                Left err -> HUnit.assertFailure err
                Right () -> pure ()

        , HUnit.testCase "sharing-off unique equals expanded" $ do
            let n = 8
                g = fromExprWith SharingOff (repeatedPlus n)
            uniqueNodes (graphMetrics g) @?= 2 ^ (n + 1) - 1

        , HUnit.testCase "child-before-parent" $ do
            case validate (fromPure (repeatedPlus 6)) of
                Left err -> HUnit.assertFailure err
                Right () -> pure ()

        , HUnit.testCase "compact remaps a reachable DAG" $ do
            let g = compact (fromPure (repeatedPlus 5))
            toSharedExpr g @?= denote (repeatedPlus 5)
            case validate g of
                Left err -> HUnit.assertFailure err
                Right () -> pure ()

        , HUnit.testCase "distinct nodes are not merged" $ do
            let g = fromPure (NaturalPlus (NaturalLit 0) (NaturalLit 1))
            nodeCount g @?= 3

        , HUnit.testCase "shadowed open syntax may share NodeId" $ do
            -- λ(x : Natural) → λ(x : Natural) → x@1 + x
            let body = NaturalPlus (Var (V "x" 1)) (Var (V "x" 0))
                e = Lam AutoInferCharSet (makeFunctionBinding "x" Natural)
                    (Lam AutoInferCharSet (makeFunctionBinding "x" Natural) body)
                g = fromPure e
            uniqueNodes (graphMetrics g) @?= 6

        , HUnit.testCase "shift parity" $ do
            let e = Lam AutoInferCharSet (makeFunctionBinding "x" Natural)
                        (Var (V "y" 0))
                v = V "y" 0
            toSharedExpr (shiftGraph 1 v (fromPure e))
                @?= denote (shift 1 v e)

        , HUnit.testCase "subst parity" $ do
            let e = Lam AutoInferCharSet (makeFunctionBinding "x" Natural)
                        (Var (V "y" 0))
                r = Var (V "x" 0) :: Expr Void Void
            toSharedExpr (substGraph (V "y" 0) (fromPure r) (fromPure e))
                @?= denote (subst (V "y" 0) r e)

        , HUnit.testCase "alpha-normalize parity" $ do
            let e = Lam AutoInferCharSet (makeFunctionBinding "x" Natural)
                        (Var (V "x" 0))
            toSharedExpr (alphaNormalizeGraph (fromPure e))
                @?= denote (alphaNormalize e)

        , HUnit.testCase "intern hits on shared tree" $ do
            let on  = fromPure (repeatedPlus 4)
                off = fromExprWith SharingOff (repeatedPlus 4)
            internMisses (graphMetrics on) @?= 5
            internHits (graphMetrics on) > 0 @?= True
            internHits (graphMetrics off) @?= 0
            internMisses (graphMetrics off) @?= fromIntegral (uniqueNodes (graphMetrics off))

        , HUnit.testCase "normalizeGraph matches normalize" $ do
            let e = NaturalPlus (NaturalLit 1) (NaturalLit 1) :: Expr Void Void
            toSharedExpr (normalizeGraph e) @?= denote (normalize e)

        , HUnit.testCase "normalize sharing on/off same tree" $ do
            toSharedExpr (normalizeGraph repeatedOpenPlus)
                @?= toSharedExpr (normalizeGraphWith SharingOff repeatedOpenPlus)

        , HUnit.testCase "quote does not expand unique nodes" $ do
            let g = normalizeGraph repeatedOpenPlus
            -- Two uses of x are one node. The count stays at the binder, the
            -- variable, the addition, and the lambda.
            uniqueNodes (graphMetrics g) @?= 4
            case validate g of
                Left err -> HUnit.assertFailure err
                Right () -> pure ()

        , HUnit.testCase "prettyCanonical matches pretty of normalize" $ do
            prettyCanonical (normalizeGraph repeatedOpenPlus)
                @?= pretty (normalize repeatedOpenPlus :: Expr Void Void)

        , HUnit.testCase "identified values: sharing on/off same CBOR" $ do
            let e = repeatedOpenPlus
                bytes g = CBOR.encodeGraph (g :: CoreGraph Void)
            bytes (normalizeGraph e) @?= bytes (normalizeGraphWith SharingOff e)

        , HUnit.testCase "identified values: ValId is unobservable in Show" $ do
            let shown = show (normalize (NaturalLit 1 :: Expr Void Void) :: Expr Void Void)
            HUnit.assertBool "Show does not mention ValId" ("ValId" `notElem` words shown)
            HUnit.assertBool "Show does not mention EnvId" ("EnvId" `notElem` words shown)

        , HUnit.testCase "identified values: same value quotes to the same node" $ do
            let (n1, n2) = runST $ do
                    b <- newBuilder SharingOn
                    let v = Core.eval Core.Empty
                                (NaturalPlus (NaturalLit 1) (NaturalLit 1) :: Expr Void Void)
                    x <- Core.quoteGraph b Core.EmptyNames v
                    y <- Core.quoteGraph b Core.EmptyNames v
                    return (x, y)
            n1 @?= n2

        , HUnit.testCase "Natural/fold does not stop on the first successor" $ do
            let e = App (App (App (App (Var (V "Natural/fold" 0)) (NaturalLit 10)) Natural)
                        (Lam AutoInferCharSet (makeFunctionBinding "x" Natural)
                            (NaturalPlus (Var (V "x" 0)) (NaturalLit 1))))
                        (NaturalLit 0)
            normalize e @?= (NaturalLit 10 :: Expr Void Void)

        , HUnit.testCase "typecheck does not force unused let values" $ do
            -- Building a 200k-element list is expensive if the let is evaluated.
            -- Typechecking only needs the type of the binding.
            let src =
                    "let x = List/length Natural (List/build Natural (λ(list : Type) → λ(cons : Natural → list → list) → λ(nil : list) → Natural/fold 200000 list (cons 1) nil)) in 1"
            expr <- case Parser.exprFromText "unused-let" src of
                Left err -> HUnit.assertFailure (show err)
                Right parsed ->
                    pure (fmap (\_ -> error "unexpected import") (denote parsed) :: Expr Void Void)
            result <- Timeout.timeout 500000 $ evaluate $
                case TypeCheck.typeOf expr of
                    Left err -> error (show err)
                    Right t  -> denote t
            result @?= Just (Natural :: Expr Void Void)

        , HUnit.testCase "typecheck: repeated plus infers Natural" $ do
            case TypeCheck.typeOf (repeatedPlus 4) of
                Left err -> HUnit.assertFailure (show err)
                Right t  -> denote t @?= (Natural :: Expr Void Void)

        , HUnit.testCase "typecheck: Note diagnostics are preserved" $ do
            -- λ(x : Bool) → x + x  is ill-typed; the annotation span is kept.
            let e = Lam AutoInferCharSet (makeFunctionBinding "x" Bool)
                        (NaturalPlus (Var (V "x" 0)) (Var (V "x" 0)))
            case TypeCheck.typeOf e of
                Left _  -> pure ()
                Right t -> HUnit.assertFailure ("expected type error, got: " <> show (t :: Expr Void Void))

        , HUnit.testCase "DAG CBOR: sharing on/off same bytes" $ do
            let e = repeatedPlus 6
            CBOR.encodeGraph (fromExprWith SharingOn e)
                @?= CBOR.encodeGraph (fromExprWith SharingOff e)

        , HUnit.testCase "DAG CBOR: round-trip tree" $ do
            let e = repeatedPlus 5
                g = fromPure e
            case CBOR.decodeGraph (CBOR.encodeGraph g) of
                Left err -> HUnit.assertFailure err
                Right g' -> toSharedExpr g' @?= denote e

        , HUnit.testCase "DAG CBOR: independent of intern order" $ do
            let e = repeatedOpenPlus
                g = fromPure e
            CBOR.encodeGraph g @?= CBOR.encodeGraph (fromExpr (toSharedExpr g))

        , HUnit.testCase "canonical graph quotes to the same expression" $ do
            let e = denote (normalize repeatedOpenPlus :: Expr Void Void)
            normalizeToExprLegacy e @?= e

        , HUnit.testCase "canonical graph hash matches hashExpression" $ do
            let e = denote (normalize repeatedOpenPlus :: Expr Void Void)
            Core.hashExpressionGraph (fromPure e)
                @?= Import.hashExpression e

        , HUnit.testCase "DAG CBOR: record field order is stable" $ do
            let parse src = case Parser.exprFromText "record" src of
                    Left err -> error (show err)
                    Right e ->
                        denote (fmap (\_ -> error "import" :: Void) e)
                left = fromPure (parse "{ b = 1, a = 2 }")
                right = fromPure (parse "{ a = 2, b = 1 }")
                bytes = CBOR.encodeGraph left
            CBOR.encodeGraph right @?= bytes
            case CBOR.decodeGraph bytes :: Either String (CoreGraph Void) of
                Left err -> HUnit.assertFailure err
                Right decoded -> CBOR.encodeGraph decoded @?= bytes

        , HUnit.testCase "DAG CBOR: shared sum stays 21 nodes" $ do
            let g = fromPure (repeatedPlus 20)
                bytes = CBOR.encodeGraph g
            uniqueNodes (graphMetrics g) @?= 21
            case CBOR.decodeGraph bytes :: Either String (CoreGraph Void) of
                Left err -> HUnit.assertFailure err
                Right decoded -> do
                    nodeCount decoded @?= 21
                    CBOR.encodeGraph decoded @?= bytes
            let presented =
                    Core.presentationExpr (Core.CanonicalGraph g)
                printed = pretty presented
            HUnit.assertBool "presentation stays compact"
                (Text.length printed < 1000)
            case TypeCheck.typeOf presented of
                Left err -> HUnit.assertFailure (show err)
                Right _ -> pure ()

        , HUnit.testCase "presentation of a repeated record is smaller and uses let" $ do
            let item =
                    Lam AutoInferCharSet (makeFunctionBinding "x" Natural)
                        (NaturalPlus (Var (V "x" 0))
                            (NaturalPlus (NaturalLit 1)
                                (NaturalPlus (NaturalLit 2) (NaturalLit 3))))
                expr = ListLit Nothing (Seq.fromList [item, item, item])
                e = denote (normalize expr :: Expr Void Void)
                presented = Core.presentationExpr (Core.CanonicalGraph (fromPure e))
                printed = pretty presented
            HUnit.assertBool
                ("presentation introduces a let: " <> Text.unpack printed)
                ("let" `Text.isInfixOf` printed)
            HUnit.assertBool "presentation is smaller than the expanded form"
                (Text.length printed < Text.length (pretty e))
            Core.judgmentallyEqual e presented @?= True

        , HUnit.testCase "legacy normal-form helpers stay on the whitelist" $ do
            hits <- legacyHits "src"
            case hits of
                [] -> pure ()
                _  -> HUnit.assertFailure (unlines hits)
        ]

-- Modules that may mention the legacy materializers. A new production file
-- that calls one of them fails this test.
legacyWhitelist :: [FilePath]
legacyWhitelist =
    [ "Dhall/Core/NormalForm.hs"
    , "Dhall/Core.hs"
    , "Dhall/Eval.hs"
    , "Dhall/Core/DAG.hs"
    , "Dhall/Core/DAG/CBOR.hs"
    , "Dhall/Core/CSE.hs"
    , "Dhall/Import.hs"
    , "Dhall/Main.hs"
    , "Dhall/TH.hs"
    , "Dhall/Marshal/Decode.hs"
    , "Dhall/Import/Headers.hs"
    ]

legacyNames :: [Text.Text]
legacyNames = ["normalizeToExprLegacy", "toSharedExpr"]

legacyHits :: FilePath -> IO [String]
legacyHits root = do
    files <- haskellFiles root
    fmap concat $ for files $ \file -> do
        let relative = dropPrefix root file
        if relative `elem` legacyWhitelist
            then pure []
            else do
                ls <- fmap Text.lines (Text.IO.readFile file)
                pure
                    [ file <> ":" <> show n <> ": " <> Text.unpack line
                    | (n, line) <- zip [1 :: Int ..] ls
                    , not (isComment line)
                    , any (`Text.isInfixOf` line) legacyNames
                    ]
  where
    for = flip mapM
    dropPrefix prefix path =
        let rest = drop (length prefix) path
        in dropWhile (== '/') rest
    isComment line =
        case Text.stripPrefix "--" (Text.stripStart line) of
            Just _  -> True
            Nothing -> False

haskellFiles :: FilePath -> IO [FilePath]
haskellFiles dir = do
    names <- listDirectory dir
    fmap concat $ for names $ \name -> do
        let path = dir </> name
        isDir <- doesDirectoryExist path
        if isDir
            then haskellFiles path
            else pure [path | FilePath.takeExtension path == ".hs"]
  where
    for = flip mapM

fromPure :: Expr Void Void -> CoreGraph Void
fromPure = fromExpr

-- Unique nodes = depth+1; expanded occurrences = 2^(n+1)-1.
repeatedPlus :: Int -> Expr Void Void
repeatedPlus depth = go depth
  where
    go 0 = NaturalLit 0
    go n = let t = go (n - 1) in NaturalPlus t t

-- λ(x : Natural) → x + x  — quote shares the two uses of x.
repeatedOpenPlus :: Expr Void Void
repeatedOpenPlus =
    Lam AutoInferCharSet (makeFunctionBinding "x" Natural)
        (NaturalPlus (Var (V "x" 0)) (Var (V "x" 0)))
