{-# LANGUAGE OverloadedStrings #-}

module Dhall.Test.Normalization where

import Control.Exception (SomeException, evaluate, try)
import Data.List       (isInfixOf)
import Data.Text       (Text)
import Data.Void       (Void)
import Dhall.Core      (Expr (..), Var (..), throws)
import Dhall.Eval      (Val (..), forceAccWHNF)
import System.FilePath ((</>))
import Test.Tasty      (TestTree)

import qualified Data.Text        as Text
import qualified Data.Text.IO     as Text.IO
import qualified Dhall.Context    as Context
import qualified Dhall.Core       as Core
import qualified Dhall.Import     as Import
import qualified Dhall.Map        as Map
import qualified Dhall.Parser     as Parser
import qualified Dhall.Test.Util  as Test.Util
import qualified Dhall.TypeCheck  as TypeCheck
import qualified System.FilePath  as FilePath
import qualified Test.Tasty       as Tasty
import qualified Test.Tasty.HUnit as Tasty.HUnit
import qualified Turtle

normalizationDirectory :: FilePath
normalizationDirectory = "./dhall-lang/tests/normalization/success"

unitDirectory :: FilePath
unitDirectory = normalizationDirectory </> "unit/"

getTests :: IO TestTree
getTests = do
    let pattern = Turtle.chars <* "A.dhall"

    let normalizationFiles = do
            path <- FilePath.normalise <$> Turtle.lstree normalizationDirectory

            unitDirectory `Test.Util.pathNotPrefixOf` path

            return path

    betaNormalizationTests <- Test.Util.discover pattern betaNormalizationTest normalizationFiles

    alphaNormalizationTests <-
        Test.Util.discover pattern alphaNormalizationTest
            (Turtle.lstree "./dhall-lang/tests/alpha-normalization/success/")

    let unitTestFiles = Turtle.lstree unitDirectory

    unitTests <- Test.Util.discover pattern unitTest unitTestFiles

    let testTree =
            Tasty.testGroup "normalization"
                [ Tasty.testGroup "beta-normalization"
                    [ betaNormalizationTests
                    ]
                , Tasty.testGroup "unit tests"
                    [ unitTests
                    , boolEqNeMatrix
                    , naturalFoldForcing
                    ]
                , Tasty.testGroup "alpha-normalization"
                    [ alphaNormalizationTests
                    ]
                , customization
                ]

    return testTree

customization :: TestTree
customization =
    Tasty.testGroup "customization"
        [ simpleCustomization
        , nestedReduction
        ]

simpleCustomization :: TestTree
simpleCustomization = Tasty.HUnit.testCase "simpleCustomization" $ do
    let tyCtx =
            Context.insert
                "min"
                (Pi mempty "_" Natural (Pi mempty "_" Natural Natural))
                Context.empty

        valCtx e =
            case e of
                App (App (Var (V "min" 0)) (NaturalLit x)) (NaturalLit y) ->
                    pure (Just (NaturalLit (min x y)))
                _ ->
                    pure Nothing

    e <- Test.Util.codeWith tyCtx "min (min 11 12) 8 + 1"

    Test.Util.assertNormalizesToWith valCtx e "9"

nestedReduction :: TestTree
nestedReduction = Tasty.HUnit.testCase "doubleReduction" $ do
    minType        <- Context.insert "min"        <$> Test.Util.code "Natural → Natural → Natural"
    fiveorlessType <- Context.insert "fiveorless" <$> Test.Util.code "Natural → Natural"
    wurbleType     <- Context.insert "wurble"     <$> Test.Util.code "Natural → Natural"

    let tyCtx = minType . fiveorlessType . wurbleType $ Context.empty

        valCtx e =
            case e of
                App (App (Var (V "min" 0)) (NaturalLit x)) (NaturalLit y) ->
                    pure (Just (NaturalLit (min x y)))
                App (Var (V "wurble" 0)) (NaturalLit x) ->
                    pure (Just (App (Var (V "fiveorless" 0)) (NaturalPlus (NaturalLit x) (NaturalLit 2))))
                App (Var (V "fiveorless" 0)) (NaturalLit x) ->
                    pure (Just (App (App (Var (V "min" 0)) (NaturalLit x)) (NaturalPlus (NaturalLit 3) (NaturalLit 2))))
                _ ->
                    pure Nothing

    e <- Test.Util.codeWith tyCtx "wurble 6"

    Test.Util.assertNormalizesToWith valCtx e "5"

alphaNormalizationTest :: Text -> TestTree
alphaNormalizationTest prefix = do
    let prefixString = Text.unpack prefix

    Tasty.HUnit.testCase prefixString $ do
        let actualPath   = prefixString <> "A.dhall"
        let expectedPath = prefixString <> "B.dhall"

        actualCode   <- Text.IO.readFile actualPath
        expectedCode <- Text.IO.readFile expectedPath

        actualExpr <- throws (Parser.exprFromText mempty actualCode)

        actualResolved <- Import.assertNoImports actualExpr

        let actualNormalized = Core.alphaNormalize (Core.denote actualResolved)

        expectedExpr <- throws (Parser.exprFromText mempty expectedCode)

        expectedResolved <- Import.assertNoImports expectedExpr

        let expectedNormalized = Core.denote expectedResolved :: Expr Void Void

        let message =
                "The alpha-normalized expression did not match the expected output"

        Tasty.HUnit.assertEqual message expectedNormalized actualNormalized

{- Unit tests don't type-check, so we only verify that they normalize to the
   expected output
-}
unitTest :: Text -> TestTree
unitTest prefix = do
    let expectedFailures = []

    let prefixString = Text.unpack prefix

    Test.Util.testCase prefix expectedFailures $ do
        let actualPath   = prefixString <> "A.dhall"
        let expectedPath = prefixString <> "B.dhall"

        actualCode   <- Text.IO.readFile actualPath
        expectedCode <- Text.IO.readFile expectedPath

        actualExpr <- throws (Parser.exprFromText mempty actualCode)

        actualResolved <- Import.assertNoImports actualExpr

        let actualNormalized =
                Core.alphaNormalize
                    (Core.normalize actualResolved :: Expr Void Void)

        expectedExpr <- throws (Parser.exprFromText mempty expectedCode)

        expectedResolved <- Import.assertNoImports expectedExpr

        let expectedNormalized =
                Core.alphaNormalize (Core.denote expectedResolved)

        let message =
                "The normalized expression did not match the expected output"

        Tasty.HUnit.assertEqual message expectedNormalized actualNormalized

betaNormalizationTest :: Text -> TestTree
betaNormalizationTest prefix = do
    let prefixString = Text.unpack prefix

    Tasty.HUnit.testCase prefixString $ do
        let actualCode = Test.Util.toDhallPath (prefix <> "A.dhall")

        let expectedPath = prefixString <> "B.dhall"
        expectedCode <- Text.IO.readFile expectedPath

        actualExpr <- throws (Parser.exprFromText mempty actualCode)

        actualResolved <- Import.load actualExpr

        _ <- throws (TypeCheck.typeOf actualResolved)

        let actualNormalized =
                Core.alphaNormalize
                    (Core.normalize actualResolved :: Expr Void Void)

        expectedExpr <- throws (Parser.exprFromText mempty expectedCode)

        expectedResolved <- Import.load expectedExpr

        _ <- throws (TypeCheck.typeOf expectedResolved)

        -- Use `denote` instead of `normalize` to enforce that the expected
        -- expression is already in normal form
        let expectedNormalized =
                Core.alphaNormalize (Core.denote expectedResolved)

        let message =
                "The beta-normalized expression did not match the expected output"

        Tasty.HUnit.assertEqual message expectedNormalized actualNormalized

-- | Literal and neutral cases for 'BoolEQ' and 'BoolNE' across default
-- evaluation, the custom-normalizer path, and 'isNormalized'.
boolEqNeMatrix :: TestTree
boolEqNeMatrix =
    Tasty.testGroup "BoolEQ/BoolNE literal and neutral matrix"
        [ boolCase "True == x reduces to x" (BoolEQ true x) x False
        , boolCase "x == True reduces to x" (BoolEQ x true) x False
        , boolCase "True == False is False" (BoolEQ true false) false False
        , boolCase "True == True is True" (BoolEQ true true) true False
        , boolCase "x == x is True" (BoolEQ x x) true False
        , boolCase "x == y stays BoolEQ" (BoolEQ x y) (BoolEQ x y) True
        , boolCase "False /= x reduces to x" (BoolNE false x) x False
        , boolCase "x /= False reduces to x" (BoolNE x false) x False
        , boolCase "True /= False is True" (BoolNE true false) true False
        , boolCase "True /= True is False" (BoolNE true true) false False
        , boolCase "x /= x is False" (BoolNE x x) false False
        , boolCase "x /= y stays BoolNE" (BoolNE x y) (BoolNE x y) True
        ]
  where
    true = BoolLit True
    false = BoolLit False
    x = Var (V "x" 0)
    y = Var (V "y" 0)

    custom = Core.ReifiedNormalizer (\_ -> pure Nothing)

    boolCase
        :: String
        -> Expr Void Void
        -> Expr Void Void
        -> Bool
        -> TestTree
    boolCase name expression expected alreadyNormal =
        Tasty.HUnit.testCase name $ do
            let denoted = Core.denote expression
            let evalNF = Core.normalize denoted
            let customNF = Core.normalizeWith (Just custom) denoted
            Tasty.HUnit.assertEqual "default evaluator" expected evalNF
            Tasty.HUnit.assertEqual "normalizeWith" expected customNF
            Tasty.HUnit.assertEqual
                "isNormalized of the input"
                alreadyNormal
                (Core.isNormalized expression)
            Tasty.HUnit.assertBool
                "normal form is recognized as normalized"
                (Core.isNormalized evalNF)

-- | 'forceAccWHNF' must sequence a Natural record field and must leave a
-- List field as a thunk. The fields are built with 'fmap', so they stay
-- unevaluated until the walk forces them. A timeout on a Dhall fold does
-- not distinguish those two outcomes.
naturalFoldForcing :: TestTree
naturalFoldForcing =
    Tasty.testGroup "Natural/fold accumulator forcing"
        [ Tasty.HUnit.testCase "forces a Natural record field" $ do
            let value = mixedRecord (error "Natural field stayed lazy") (VListLit Nothing mempty)
            forced <- try (evaluate (forceAccWHNF mixedType value))
            case forced of
                Left err ->
                    Tasty.HUnit.assertBool
                        (show (err :: SomeException))
                        ("Natural field stayed lazy" `isInfixOf` show err)
                Right _ ->
                    Tasty.HUnit.assertFailure "Natural record field was not forced"
        , Tasty.HUnit.testCase "leaves a List record field lazy" $ do
            let value = mixedRecord (VNaturalLit 1) (error "List field was forced")
            _ <- evaluate (forceAccWHNF mixedType value)
            return ()
        , Tasty.HUnit.testCase "mixed-record fold still projects the counter" $ do
            parsed <-
                throws
                    ( Parser.exprFromText
                        "mixed-record-fold"
                        ( Text.unlines
                            [ "let Acc = { n : Natural, xs : List Natural }"
                            , "let step = λ(acc : Acc) → { n = acc.n + 1, xs = acc.xs }"
                            , "let start = { n = 0, xs = [] : List Natural }"
                            , "in  (Natural/fold 5 Acc step start).n"
                            ]
                        )
                    )
            let resolved = fmap (\_ -> error "unexpected import") parsed
            (Core.normalize (Core.denote resolved) :: Core.Expr Void Void)
                Tasty.HUnit.@?= Core.NaturalLit 5
        , Tasty.HUnit.testCase "list append fold length under default evaluation" $
            assertFoldLength Core.normalize
        , Tasty.HUnit.testCase "list append fold length under normalizeWith" $
            assertFoldLength
                (\expression -> Core.normalizeWith (Just custom) expression)
        ]
  where
    custom = Core.ReifiedNormalizer (\_ -> pure Nothing)

    assertFoldLength
        :: (Core.Expr Void Void -> Core.Expr Void Void)
        -> IO ()
    assertFoldLength normalizeIt = do
        parsed <-
            throws
                ( Parser.exprFromText
                    "list-append-fold"
                    ( Text.unlines
                        [ "List/length Natural"
                        , "  ( Natural/fold 5 (List Natural)"
                        , "      (λ(xs : List Natural) → xs # [ 0 ])"
                        , "      ([] : List Natural)"
                        , "  )"
                        ]
                    )
                )
        let resolved = fmap (\_ -> error "unexpected import") parsed
        normalizeIt (Core.denote resolved) Tasty.HUnit.@?= Core.NaturalLit 5

    mixedType =
        VRecord
            (Map.fromList [ ("n", VNatural), ("xs", VList VNatural) ])

    mixedRecord n xs =
        VRecordLit (fmap choose (Map.fromList [ ("n", False), ("xs", True) ]))
      where
        choose True = xs
        choose False = n
