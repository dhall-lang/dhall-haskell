{-# LANGUAGE OverloadedStrings #-}

module Dhall.Test.CSE where

import Data.Text    (Text)
import Data.Void    (Void)
import Test.Tasty   (TestTree)

import qualified Data.Text                 as Text
import qualified Data.Text.IO              as Text.IO
import qualified Dhall.Core                as Core
import qualified Dhall.Parser              as Parser
import qualified Dhall.Pretty              as Pretty
import qualified Dhall.Test.Util           as Test.Util
import qualified Prettyprinter.Render.Text as Doc.Render.Text
import qualified Test.Tasty                as Tasty
import qualified Test.Tasty.HUnit          as Tasty.HUnit
import qualified Turtle

cseDirectory :: FilePath
cseDirectory = "./tests/Dhall/Test/CSE"

getTests :: IO TestTree
getTests = do
    cseTests <- Test.Util.discover (Turtle.chars <* "A.dhall") cseTest (Turtle.lstree cseDirectory)

    let testTree =
            Tasty.testGroup
                "CSE"
                [ cseTests
                , thresholdTests
                ]

    return testTree

thresholdTests :: TestTree
thresholdTests =
    Tasty.testGroup "minimum size"
        [ staysUnchanged "high threshold excludes a repeated union"
            100 "[ < A | B | C >.A, < A | B | C >.B ]"
        , staysUnchanged "default threshold excludes two-node expressions"
            (Core.cseMinNodes Core.defaultCSEOptions) "[ Some 1, Some 1 ]"
        ]
  where
    staysUnchanged name minSize source = Tasty.HUnit.testCase name $ do
        (_, parsed) <- Core.throws (Parser.exprAndHeaderFromText mempty source)
        let input = Core.denote parsed
            opts = Core.defaultCSEOptions { Core.cseMinNodes = minSize }
        Tasty.HUnit.assertEqual "CSE should leave the input unchanged"
            (format input) (format (Core.cse opts input))

format :: Core.Expr Void Core.Import -> Text
format expr =
    let renotedExpr = Core.renote expr :: Core.Expr Parser.Src Core.Import
        doc         = Pretty.prettyCharacterSet Pretty.Unicode renotedExpr <> "\n"
        docStream   = Pretty.layout doc
    in
        Doc.Render.Text.renderStrict docStream

cseTest :: Text -> TestTree
cseTest prefix =
    Tasty.HUnit.testCase (Text.unpack prefix) $ do
        let inputFile  = Text.unpack (prefix <> "A.dhall")
        let outputFile = Text.unpack (prefix <> "B.dhall")

        inputText <- Text.IO.readFile inputFile

        (_, parsedInput) <- Core.throws (Parser.exprAndHeaderFromText mempty inputText)

        let denotedInput = Core.denote parsedInput

        let actualExpression = Core.cse Core.defaultCSEOptions denotedInput

        let actualText = format actualExpression

        expectedText <- Text.IO.readFile outputFile

        let message = "The CSE'd expression did not match the expected output"

        Tasty.HUnit.assertEqual message expectedText actualText
        Tasty.HUnit.assertBool "CSE changed the expression's meaning"
            (Core.judgmentallyEqual denotedInput actualExpression)
