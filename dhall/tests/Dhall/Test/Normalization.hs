{-# LANGUAGE OverloadedStrings #-}

module Dhall.Test.Normalization where

import Control.Exception (SomeException, evaluate, try)
import Data.List       (isInfixOf)
import Data.Text       (Text)
import Data.Void       (Void)
import Dhall.Core      (Expr (..), Var (..), throws)
import System.CPUTime  (getCPUTime)
import System.FilePath ((</>))
import System.Timeout  (timeout)
import Test.Tasty      (TestTree)

import qualified Data.Sequence    as Sequence
import qualified Data.Text        as Text
import qualified Data.Text.IO     as Text.IO
import qualified Dhall.Context    as Context
import qualified Dhall.Core       as Core
import qualified Dhall.Eval       as Eval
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
        , naturalEqualTest
        , naturalLessThanTest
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

naturalEqualTest :: TestTree
naturalEqualTest = Tasty.HUnit.testCase "Natural/equal" $ do
    let tyCtx =
            Context.insert
                "Natural/equal"
                (Pi mempty "_" Natural (Pi mempty "_" Natural Bool))
                Context.empty

        valCtx e =
            case e of
                App (App (Var (V "Natural/equal" 0)) (NaturalLit x)) (NaturalLit y) ->
                    pure (Just (BoolLit (x == y)))
                _ ->
                    pure Nothing

    -- Test equal numbers
    e1 <- Test.Util.codeWith tyCtx "Natural/equal 5 5"
    Test.Util.assertNormalizesToWith valCtx e1 "True"

    -- Test unequal numbers
    e2 <- Test.Util.codeWith tyCtx "Natural/equal 5 7"
    Test.Util.assertNormalizesToWith valCtx e2 "False"

    -- Test with zero
    e3 <- Test.Util.codeWith tyCtx "Natural/equal 0 0"
    Test.Util.assertNormalizesToWith valCtx e3 "True"

    -- Test with larger numbers
    e4 <- Test.Util.codeWith tyCtx "Natural/equal 42 42"
    Test.Util.assertNormalizesToWith valCtx e4 "True"

    -- Test partial application (should not reduce)
    e5 <- Test.Util.codeWith tyCtx "Natural/equal 3"
    Test.Util.assertNormalizesToWith valCtx e5 "Natural/equal 3"

naturalLessThanTest :: TestTree
naturalLessThanTest = Tasty.HUnit.testCase "Natural/lessThan" $ do
    let tyCtx =
            Context.insert
                "Natural/lessThan"
                (Pi mempty "_" Natural (Pi mempty "_" Natural Bool))
                Context.empty

        valCtx e =
            case e of
                App (App (Var (V "Natural/lessThan" 0)) (NaturalLit x)) (NaturalLit y) ->
                    pure (Just (BoolLit (x < y)))
                _ ->
                    pure Nothing

    -- Test less than
    e1 <- Test.Util.codeWith tyCtx "Natural/lessThan 5 7"
    Test.Util.assertNormalizesToWith valCtx e1 "True"

    -- Test not less than
    e2 <- Test.Util.codeWith tyCtx "Natural/lessThan 7 5"
    Test.Util.assertNormalizesToWith valCtx e2 "False"

    -- Test equal numbers
    e3 <- Test.Util.codeWith tyCtx "Natural/lessThan 5 5"
    Test.Util.assertNormalizesToWith valCtx e3 "False"

    -- Test with zero
    e4 <- Test.Util.codeWith tyCtx "Natural/lessThan 0 1"
    Test.Util.assertNormalizesToWith valCtx e4 "True"

    e5 <- Test.Util.codeWith tyCtx "Natural/lessThan 1 0"
    Test.Util.assertNormalizesToWith valCtx e5 "False"

    -- Test partial application (should not reduce)
    e6 <- Test.Util.codeWith tyCtx "Natural/lessThan 3"
    Test.Util.assertNormalizesToWith valCtx e6 "Natural/lessThan 3"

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

-- | The Natural/fold record walk must sequence a Natural field and must
-- leave a List field as a thunk. The payloads stay unevaluated until the
-- walk forces them. Growth checks at two sizes cover the default evaluator
-- and 'normalizeWithM'.
naturalFoldForcing :: TestTree
naturalFoldForcing =
    Tasty.testGroup "Natural/fold accumulator forcing"
        [ Tasty.HUnit.testCase "forces a Natural record field" $ do
            forced <-
                try
                    ( evaluate
                        ( forceMixedRecordFields
                            (error "Natural field stayed lazy")
                            ()
                        )
                    )
            case forced of
                Left err ->
                    Tasty.HUnit.assertBool
                        (show (err :: SomeException))
                        ("Natural field stayed lazy" `isInfixOf` show err)
                Right _ ->
                    Tasty.HUnit.assertFailure "Natural record field was not forced"
        , Tasty.HUnit.testCase "leaves a List record field lazy" $ do
            _ <-
                evaluate
                    (forceMixedRecordFields () (error "List field was forced"))
            return ()
        , Tasty.HUnit.testCase "mixed-record fold still projects the counter" $
            assertMixedRecord 5 Core.normalize
        , Tasty.HUnit.testCase "list append fold length under default evaluation" $
            assertFoldLength 5 Core.normalize
        , Tasty.HUnit.testCase "list append fold length under normalizeWith" $
            assertFoldLength 5 customNormalize
        , Tasty.HUnit.testCase "mixed-record fold growth under default evaluation" $
            assertGrowth
                "mixed-record default"
                2000
                8000
                (assertMixedRecordTimed (Core.normalize :: Core.Expr Void Void -> Core.Expr Void Void))
        , Tasty.HUnit.testCase "mixed-record fold growth under normalizeWith" $
            assertGrowth
                "mixed-record normalizeWith"
                400
                1600
                (assertMixedRecordTimed customNormalize)
        , Tasty.HUnit.testCase "list append fold growth under default evaluation" $
            assertGrowth
                "list-append default"
                80
                320
                (assertFoldLengthTimed (Core.normalize :: Core.Expr Void Void -> Core.Expr Void Void))
        , Tasty.HUnit.testCase "list append fold growth under normalizeWith" $
            assertGrowth
                "list-append normalizeWith"
                40
                160
                (assertFoldLengthTimed customNormalize)
        ]
  where
    custom = Core.ReifiedNormalizer (\_ -> pure Nothing)

    customNormalize
        :: Core.Expr Void Void
        -> Core.Expr Void Void
    customNormalize expression =
        Core.normalizeWith (Just custom) expression

    mixedType =
        Eval.VRecord
            ( Map.fromList
                [ ("n", Eval.VNatural)
                , ("xs", Eval.VList Eval.VNatural)
                ]
            )

    -- | Walk @{ n : Natural, xs : List Natural }@ with unevaluated payloads.
    forceMixedRecordFields n xs =
        Eval.forceAccWHNF mixedType value `seq` ()
      where
        value =
            Eval.VRecordLit
                (fmap choose (Map.fromList [ ("n", False), ("xs", True) ]))

        choose True =
            xs `seq` Eval.VListLit Nothing Sequence.empty
        choose False =
            n `seq` Eval.VNaturalLit 0

    assertMixedRecord
        :: Integer
        -> (Core.Expr Void Void -> Core.Expr Void Void)
        -> IO ()
    assertMixedRecord n normalizeIt = do
        expression <- mixedRecordExpr n
        normalizeIt expression Tasty.HUnit.@?= Core.NaturalLit (fromInteger n)

    assertFoldLength
        :: Integer
        -> (Core.Expr Void Void -> Core.Expr Void Void)
        -> IO ()
    assertFoldLength n normalizeIt = do
        expression <- listAppendExpr n
        normalizeIt expression Tasty.HUnit.@?= Core.NaturalLit (fromInteger n)

    assertMixedRecordTimed
        :: (Core.Expr Void Void -> Core.Expr Void Void)
        -> Integer
        -> IO ()
    assertMixedRecordTimed normalizeIt n = do
        expression <- mixedRecordExpr n
        result <- evaluate (normalizeIt expression)
        result Tasty.HUnit.@?= Core.NaturalLit (fromInteger n)

    assertFoldLengthTimed
        :: (Core.Expr Void Void -> Core.Expr Void Void)
        -> Integer
        -> IO ()
    assertFoldLengthTimed normalizeIt n = do
        expression <- listAppendExpr n
        result <- evaluate (normalizeIt expression)
        result Tasty.HUnit.@?= Core.NaturalLit (fromInteger n)

    mixedRecordExpr n = do
        parsed <-
            throws
                ( Parser.exprFromText
                    "mixed-record-fold"
                    ( Text.unlines
                        [ "let Acc = { n : Natural, xs : List Natural }"
                        , "let step = λ(acc : Acc) → { n = acc.n + 1, xs = acc.xs }"
                        , "let start = { n = 0, xs = [] : List Natural }"
                        , "in  (Natural/fold " <> Text.pack (show n) <> " Acc step start).n"
                        ]
                    )
                )
        let resolved = fmap (\_ -> error "unexpected import") parsed
        return (Core.denote resolved :: Core.Expr Void Void)

    listAppendExpr n = do
        parsed <-
            throws
                ( Parser.exprFromText
                    "list-append-fold"
                    ( Text.unlines
                        [ "List/length Natural"
                        , "  ( Natural/fold " <> Text.pack (show n) <> " (List Natural)"
                        , "      (λ(xs : List Natural) → xs # [ 0 ])"
                        , "      ([] : List Natural)"
                        , "  )"
                        ]
                    )
                )
        let resolved = fmap (\_ -> error "unexpected import") parsed
        return (Core.denote resolved :: Core.Expr Void Void)

-- | Doubling is not enough to separate linear from quadratic work, so the
--   large size is four times the small size. Linear time grows by about 4;
--   quadratic time grows by about 16. A 10× cap leaves room for noise.
assertGrowth
    :: String
    -> Integer
    -> Integer
    -> (Integer -> IO ())
    -> IO ()
assertGrowth label small large runAt = do
    timeoutOrFail $ do
        runAt small
        smallTime <- bestOf 3 (timeAction (runAt small))
        largeTime <- bestOf 3 (timeAction (runAt large))
        let ratio = largeTime / max smallTime 0.001
        Tasty.HUnit.assertBool
            ( label
                <> ": "
                <> show small
                <> " took "
                <> show smallTime
                <> "s, "
                <> show large
                <> " took "
                <> show largeTime
                <> "s (ratio "
                <> show ratio
                <> ")"
            )
            ( (smallTime < 0.005 && largeTime < 0.05) || ratio <= 10 )

timeoutOrFail :: IO () -> IO ()
timeoutOrFail action = do
    finished <- timeout (10 * 1000000) action
    case finished of
        Nothing ->
            Tasty.HUnit.assertFailure "fold growth check timed out"
        Just () ->
            return ()

timeAction :: IO () -> IO Double
timeAction action = do
    start <- getCPUTime
    action
    end <- getCPUTime
    return (fromIntegral (end - start) / 1e12)

bestOf :: Int -> IO Double -> IO Double
bestOf n action = minimum <$> sequence (replicate n action)
