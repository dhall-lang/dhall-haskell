{-# LANGUAGE OverloadedStrings #-}

module Main where

import Data.Fix (Fix (..))
import Data.Text (Text)
import Data.Void (Void)
import Dhall.Parser (Src)
import qualified Data.Text as Text
import Nix.Expr (NExpr, NExprF (..), Params (..), VarName (..))
import qualified Nix.Pretty
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import qualified Dhall.Core as Core
import qualified Dhall.Import
import qualified Dhall.Nix
import qualified Dhall.Parser
import qualified Dhall.TypeCheck

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
    testGroup "dhall-nix"
        [ testCase "shadowed let" shadowedLet
        ]

-- | A let between two lambdas of the same name must inline the outer binding.
--
-- The let-free term names the inner binder differently, so a captured @x@ is
-- a different Nix function.
shadowedLet :: IO ()
shadowedLet = do
    shadowed <- parse "λ(x : Natural) → let p = x + 4 in λ(x : Natural) → [p, p]"
    plain <- parse "λ(x : Natural) → λ(y : Natural) → [x + 4, x + 4]"
    let norm = Core.pretty (Core.normalize shadowed)
    assertBool "normal form keeps the let" (Text.isInfixOf "let " norm)
    nixShadowed <- compile shadowed
    nixPlain <- compile plain
    assertEqual
        "let-free nix"
        (render (alpha 0 [] nixPlain))
        (render (alpha 0 [] nixShadowed))

parse :: Text -> IO (Core.Expr Src Void)
parse text = do
    parsed <- Core.throws (Dhall.Parser.exprFromText "(test)" text)
    expr <- Dhall.Import.assertNoImports parsed
    _ <- Core.throws (Dhall.TypeCheck.typeOf expr)
    pure expr

compile :: Core.Expr s Void -> IO NExpr
compile expr =
    case Dhall.Nix.dhallToNix expr of
        Left err -> assertFailure (show err)
        Right nix -> pure nix

render :: NExpr -> String
render = show . Nix.Pretty.prettyNix

-- | Rename Nix binders in binding order so two α-equal functions compare equal.
alpha :: Int -> [(VarName, Text)] -> NExpr -> NExpr
alpha n env expr =
    case unFix expr of
        NAbs (Param x) body ->
            let name = "v" <> Text.pack (show n)
            in  Fix
                    (NAbs
                        (Param (VarName name))
                        (alpha (n + 1) ((x, name) : env) body)
                    )
        NSym x ->
            Fix (NSym (VarName (maybe (varText x) id (lookup x env))))
        other ->
            Fix (fmap (alpha n env) other)

varText :: VarName -> Text
varText (VarName t) = t
