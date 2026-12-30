{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}

module Dhall.Test.Substitution where

import Control.Exception (throwIO)
import Data.Void         (Void)
import Dhall.Core        (Binding (..), Expr (..), Var (..))
import Dhall.Src         (Src)
import Numeric.Natural   (Natural)
import System.FilePath   ((</>))

import qualified Data.Either.Validation
import qualified Data.Text                  as Text
import qualified Data.Text.IO               as Text.IO
import qualified Dhall
import qualified Dhall.Core                 as Core
import qualified Dhall.Map
import qualified Dhall.Substitution
import qualified Lens.Micro                 as Lens
import qualified System.IO.Temp             as Temp
import qualified Test.Tasty                 as Tasty
import qualified Test.Tasty.HUnit           as Tasty.HUnit

import Test.Tasty.HUnit ((@?=))

data Result = Failure Integer | Success String
    deriving (Eq, Dhall.Generic, Show)

instance Dhall.FromDhall Result

substituteResult :: FilePath -> IO Result
substituteResult fp = do
    rt <- resultType
    let evaluateSettings = Lens.over Dhall.substitutions (Dhall.Map.insert "Result" rt) Dhall.defaultEvaluateSettings
    Dhall.inputFileWithSettings evaluateSettings resultDecoder fp

resultDecoder :: Dhall.Decoder Result
resultDecoder = Dhall.auto

resultType :: IO (Expr Src Void)
resultType = case Dhall.expected resultDecoder of
    Data.Either.Validation.Failure e -> throwIO e
    Data.Either.Validation.Success x -> return x

substituteFoo :: FilePath -> IO Bool
substituteFoo fp = let
    evaluateSettings = Lens.set Dhall.substitutions (Dhall.Map.fromList [("Foo", Var "Bar"), ("Bar", BoolLit True)]) Dhall.defaultEvaluateSettings
    in Dhall.inputFileWithSettings evaluateSettings Dhall.auto fp

tests :: Tasty.TestTree
tests =
    Tasty.testGroup "Substitution"
        [ noSubstitutionsIsIdentity
        , freeVariableIsSubstituted
        , unrelatedVariableIsUntouched
        , shadowedVariableInLamIsUntouched
        , shadowedVariableInPiIsUntouched
        , shadowedVariableInLetIsUntouched
        , variableReferringPastLamShadowIsSubstituted
        , letBindingValueIsSubstituted
        , substitutionAvoidsCapture
        , multipleIndependentSubstitutionsAreApplied
        , dependentSubstitutionsChain
        , dependentSubstitutionsChainThreeLevels
        , dependentSubstitutionsOnlyChainForward
        , letAnnotationIsSubstituted
        , unusedSubstitutionsUnderManyLetsAreCheapToShift
        , importedExpressionIsSubstituted
        , substitutionAnnotatesImportedChild
        , differentialSequentialSubstitution
        , substitutionIsStableWhenAppliedTwice
        ]

noSubstitutionsIsIdentity :: Tasty.TestTree
noSubstitutionsIsIdentity = Tasty.HUnit.testCase "No substitutions is the identity" $ do
    let expr = Var "x" :: Expr Void Void

    Dhall.Substitution.substitute expr Dhall.Substitution.empty @?= expr

freeVariableIsSubstituted :: Tasty.TestTree
freeVariableIsSubstituted = Tasty.HUnit.testCase "A free variable is substituted" $ do
    let expr = Var "x" :: Expr Void Void

    let substitutions = Dhall.Map.fromList [ ("x", NaturalLit 1) ]

    Dhall.Substitution.substitute expr substitutions @?= NaturalLit 1

unrelatedVariableIsUntouched :: Tasty.TestTree
unrelatedVariableIsUntouched = Tasty.HUnit.testCase "An unrelated variable is untouched" $ do
    let expr = Var "y" :: Expr Void Void

    let substitutions = Dhall.Map.fromList [ ("x", NaturalLit 1) ]

    Dhall.Substitution.substitute expr substitutions @?= expr

shadowedVariableInLamIsUntouched :: Tasty.TestTree
shadowedVariableInLamIsUntouched = Tasty.HUnit.testCase "A variable shadowed by a Lam is untouched" $ do
    --  \(x : Natural) -> x
    let expr = Lam mempty (Core.makeFunctionBinding "x" Natural) (Var "x") :: Expr Void Void

    let substitutions = Dhall.Map.fromList [ ("x", NaturalLit 1) ]

    Dhall.Substitution.substitute expr substitutions @?= expr

shadowedVariableInPiIsUntouched :: Tasty.TestTree
shadowedVariableInPiIsUntouched = Tasty.HUnit.testCase "A variable shadowed by a Pi is untouched" $ do
    --  forall (x : Type) -> x
    let expr = Pi mempty "x" (Const Core.Type) (Var "x") :: Expr Void Void

    let substitutions = Dhall.Map.fromList [ ("x", Bool) ]

    Dhall.Substitution.substitute expr substitutions @?= expr

shadowedVariableInLetIsUntouched :: Tasty.TestTree
shadowedVariableInLetIsUntouched = Tasty.HUnit.testCase "A variable shadowed by a Let is untouched" $ do
    --  let x = 5 in x
    let expr = Let (Core.makeBinding "x" (NaturalLit 5)) (Var "x") :: Expr Void Void

    let substitutions = Dhall.Map.fromList [ ("x", NaturalLit 999) ]

    Dhall.Substitution.substitute expr substitutions @?= expr

variableReferringPastLamShadowIsSubstituted :: Tasty.TestTree
variableReferringPastLamShadowIsSubstituted = Tasty.HUnit.testCase "A variable referring past a Lam shadow is substituted" $ do
    --  \(x : Natural) -> x@1
    let expr = Lam mempty (Core.makeFunctionBinding "x" Natural) (Var (V "x" 1)) :: Expr Void Void

    --  \(x : Natural) -> 1
    let expected = Lam mempty (Core.makeFunctionBinding "x" Natural) (NaturalLit 1)

    let substitutions = Dhall.Map.fromList [ ("x", NaturalLit 1) ]

    Dhall.Substitution.substitute expr substitutions @?= expected

letBindingValueIsSubstituted :: Tasty.TestTree
letBindingValueIsSubstituted = Tasty.HUnit.testCase "A Let's bound value is substituted" $ do
    --  let y = x in y
    let expr = Let (Core.makeBinding "y" (Var "x")) (Var "y") :: Expr Void Void

    --  let y = 5 in y
    let expected = Let (Core.makeBinding "y" (NaturalLit 5)) (Var "y")

    let substitutions = Dhall.Map.fromList [ ("x", NaturalLit 5) ]

    Dhall.Substitution.substitute expr substitutions @?= expected

substitutionAvoidsCapture :: Tasty.TestTree
substitutionAvoidsCapture = Tasty.HUnit.testCase "Substitution avoids variable capture" $ do
    --  \(y : Natural) -> x
    let expr = Lam mempty (Core.makeFunctionBinding "y" Natural) (Var "x") :: Expr Void Void

    --  \(y : Natural) -> y@1
    let expected = Lam mempty (Core.makeFunctionBinding "y" Natural) (Var (V "y" 1))

    let substitutions = Dhall.Map.fromList [ ("x", Var "y") ]

    Dhall.Substitution.substitute expr substitutions @?= expected

multipleIndependentSubstitutionsAreApplied :: Tasty.TestTree
multipleIndependentSubstitutionsAreApplied = Tasty.HUnit.testCase "Multiple independent substitutions are all applied" $ do
    --  \(a : Natural) -> \(b : Natural) -> x + y
    let expr =
            Lam mempty (Core.makeFunctionBinding "a" Natural)
                (Lam mempty (Core.makeFunctionBinding "b" Natural)
                    (NaturalPlus (Var "x") (Var "y"))
                ) :: Expr Void Void

    --  \(a : Natural) -> \(b : Natural) -> 2 + 3
    let expected =
            Lam mempty (Core.makeFunctionBinding "a" Natural)
                (Lam mempty (Core.makeFunctionBinding "b" Natural)
                    (NaturalPlus (NaturalLit 2) (NaturalLit 3))
                )

    let substitutions = Dhall.Map.fromList [ ("x", NaturalLit 2), ("y", NaturalLit 3) ]

    Dhall.Substitution.substitute expr substitutions @?= expected

dependentSubstitutionsChain :: Tasty.TestTree
dependentSubstitutionsChain = Tasty.HUnit.testCase "Dependent substitutions chain" $ do
    let expr = Var "Foo" :: Expr Void Void

    let substitutions = Dhall.Map.fromList [ ("Foo", Var "Bar"), ("Bar", BoolLit True) ]

    Dhall.Substitution.substitute expr substitutions @?= BoolLit True

dependentSubstitutionsChainThreeLevels :: Tasty.TestTree
dependentSubstitutionsChainThreeLevels = Tasty.HUnit.testCase "Dependent substitutions chain through multiple levels" $ do
    let expr = Var "A" :: Expr Void Void

    let substitutions = Dhall.Map.fromList [ ("A", Var "B"), ("B", Var "C"), ("C", BoolLit True) ]

    Dhall.Substitution.substitute expr substitutions @?= BoolLit True

dependentSubstitutionsOnlyChainForward :: Tasty.TestTree
dependentSubstitutionsOnlyChainForward = Tasty.HUnit.testCase "Dependent substitutions only chain forward" $ do
    let expr = Var "A" :: Expr Void Void

    let substitutions = Dhall.Map.fromList [ ("C", BoolLit True), ("B", Var "C"), ("A", Var "B") ]

    Dhall.Substitution.substitute expr substitutions @?= Var "B"

letAnnotationIsSubstituted :: Tasty.TestTree
letAnnotationIsSubstituted = Tasty.HUnit.testCase "A Let's type annotation is substituted" $ do
    --  let y : x = 5 in y
    let expr = Let (Binding Nothing "y" Nothing (Just (Nothing, Var "x")) Nothing (NaturalLit 5)) (Var "y") :: Expr Void Void

    --  let y : Natural = 5 in y
    let expected = Let (Binding Nothing "y" Nothing (Just (Nothing, Natural)) Nothing (NaturalLit 5)) (Var "y")

    let substitutions = Dhall.Map.fromList [ ("x", Natural) ]

    Dhall.Substitution.substitute expr substitutions @?= expected

selfReferentialSubstitutionIsANoop :: Tasty.TestTree
selfReferentialSubstitutionIsANoop = Tasty.HUnit.testCase "A self-referential substitution terminates as a no-op" $ do
    let expr = Var "Foo" :: Expr Void Void

    let substitutions = Dhall.Map.fromList [ ("Foo", Var "Foo") ]

    Dhall.Substitution.substitute expr substitutions @?= Var "Foo"

-- | Many unused substitution keys under nested Lets. This is the Haskell-API
-- shape (Result / schema names that do not collide with local binders). The
-- shift fast path must still apply the one matching substitution.
unusedSubstitutionsUnderManyLetsAreCheapToShift :: Tasty.TestTree
unusedSubstitutionsUnderManyLetsAreCheapToShift =
    Tasty.HUnit.testCase "Unused substitutions under nested Lets still apply a matching variable" $ do
        let body = Var "z" :: Expr Void Void

        let expr =
                foldr
                    (\i acc -> Let (Core.makeBinding (varName i) (NaturalLit 0)) acc)
                    body
                    [0 .. 63 :: Int]

        let unused =
                [ (varName i, NaturalLit (fromIntegral i))
                | i <- [0 .. 63 :: Int]
                ]

        let substitutions = Dhall.Map.fromList (("z", NaturalLit 42) : unused)

        let expected =
                foldr
                    (\i acc -> Let (Core.makeBinding (varName i) (NaturalLit 0)) acc)
                    (NaturalLit 42)
                    [0 .. 63 :: Int]

        Dhall.Substitution.substitute expr substitutions @?= expected
  where
    varName i = "x" <> Text.pack (show i)

-- | Substitutions must apply inside imported files, not only in the entry
-- expression. @substitution2.dhall@ is @./substitution1.dhall@, which uses
-- the @Result@ substitution.
importedExpressionIsSubstituted :: Tasty.TestTree
importedExpressionIsSubstituted =
    Tasty.HUnit.testCase "Substitutions apply inside imported files" $ do
        res <- substituteResult "tests/tutorial/substitution2.dhall"
        res @?= Failure 1

-- | The parent annotates the child with a substitution variable, as in
-- @./child.dhall : UserType@.  That name has to be substituted before the
-- parent is type-checked against the already-checked child.
substitutionAnnotatesImportedChild :: Tasty.TestTree
substitutionAnnotatesImportedChild =
    Tasty.HUnit.testCase "A substitution variable annotating an import is in scope" $ do
        Temp.withSystemTempDirectory "dhall-already-checked-subst" $ \dir -> do
            Text.IO.writeFile (dir </> "child.dhall") "{ x = 1 }\n"
            Text.IO.writeFile (dir </> "parent.dhall") "(./child.dhall : UserType).x\n"
            let userType =
                    Core.Record
                        (Dhall.Map.fromList
                            [ ("x", Core.makeRecordField Core.Natural) ]
                        )
                settings =
                    Lens.set
                        Dhall.substitutions
                        (Dhall.Map.fromList [ ("UserType", userType) ])
                        Dhall.defaultEvaluateSettings
            n <- Dhall.inputFileWithSettings settings Dhall.natural (dir </> "parent.dhall")
            n @?= (1 :: Natural)

-- | Apply each substitution to the current expression, in insertion order.
-- This is the sequential walker the ordered map is checked against.
sequentialSubstitute :: Expr Void Void -> Dhall.Substitution.Substitutions Void Void -> Expr Void Void
sequentialSubstitute expression substitutions =
    foldl applyOne expression (Dhall.Map.toList substitutions)
  where
    applyOne current (name, replacement) =
        Core.subst (V name 0) replacement current

differentialCase
    :: String
    -> Expr Void Void
    -> Dhall.Substitution.Substitutions Void Void
    -> Tasty.TestTree
differentialCase name expression substitutions =
    Tasty.HUnit.testCase name $
        Dhall.Substitution.substitute expression substitutions
            @?= sequentialSubstitute expression substitutions

differentialSequentialSubstitution :: Tasty.TestTree
differentialSequentialSubstitution =
    Tasty.testGroup "Differential sequential substitution"
        [ differentialCase
            "named index past a binder"
            (Lam mempty (Core.makeFunctionBinding "x" Natural) (Var (V "x" 1)))
            (Dhall.Map.fromList [ ("x", NaturalLit 1) ])
        , differentialCase
            "binder captures only the replacement value"
            (Lam mempty (Core.makeFunctionBinding "y" Natural) (Var "x"))
            (Dhall.Map.fromList [ ("x", Var "y") ])
        , differentialCase
            "a binder whose name is not substituted keeps the replacement"
            (Lam mempty (Core.makeFunctionBinding "z" Natural) (Var "x"))
            (Dhall.Map.fromList [ ("x", NaturalLit 7) ])
        , differentialCase
            "forward chaining follows insertion order"
            (Var "Foo")
            (Dhall.Map.fromList [ ("Foo", Var "Bar"), ("Bar", BoolLit True) ])
        , differentialCase
            "later keys do not rewrite earlier replacements already applied"
            (Var "A")
            (Dhall.Map.fromList [ ("C", BoolLit True), ("B", Var "C"), ("A", Var "B") ])
        ]

-- | A second pass is not stable in general. With @B@ inserted before @A@,
-- substituting @A@ yields the free name @B@, and substituting again yields
-- @True@. The import loader therefore applies the map once. See
-- "ordered substitution leaves the introduced name free".
--
-- This map is stable on a second pass only because the first pass already
-- chained @Foo@ through @Bar@ to @True@.
substitutionIsStableWhenAppliedTwice :: Tasty.TestTree
substitutionIsStableWhenAppliedTwice =
    Tasty.testGroup "Applying an ordered substitution twice"
        [ Tasty.HUnit.testCase "a fully chained map stays put" $ do
            let expression = Var "Foo" :: Expr Void Void
            let substitutions =
                    Dhall.Map.fromList [ ("Foo", Var "Bar"), ("Bar", BoolLit True) ]
            let once = Dhall.Substitution.substitute expression substitutions
            once @?= BoolLit True
            Dhall.Substitution.substitute once substitutions @?= once
        , Tasty.HUnit.testCase "a name left free by insertion order changes on a second pass" $ do
            let expression = Var "A" :: Expr Void Void
            let substitutions =
                    Dhall.Map.fromList [ ("B", BoolLit True), ("A", Var "B") ]
            let once = Dhall.Substitution.substitute expression substitutions
            once @?= Var "B"
            Dhall.Substitution.substitute once substitutions @?= BoolLit True
        ]
