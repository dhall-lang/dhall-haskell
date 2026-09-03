{-# LANGUAGE OverloadedStrings #-}

module Dhall.Test.Parser where

import Control.Applicative ((<|>))
import Data.Text       (Text)
import Data.Void       (Void)
import Dhall.Core      (Binding (..), Expr (..), Import, Var (..))
import System.FilePath ((</>))
import Test.Tasty      (TestTree)

import qualified Control.Monad        as Monad
import qualified Data.Bifunctor       as Bifunctor
import qualified Data.ByteString      as ByteString
import qualified Data.ByteString.Lazy as ByteString.Lazy
import qualified Data.HashSet         as HashSet
import qualified Data.List            as List
import qualified Data.Text            as Text
import qualified Data.Text.Encoding   as Text.Encoding
import qualified Data.Text.IO         as Text.IO
import qualified Dhall.Binary         as Binary
import qualified Dhall.Core           as Core
import qualified Dhall.Parser         as Parser
import qualified Dhall.Test.Util      as Test.Util
import qualified Test.Tasty           as Tasty
import qualified Test.Tasty.HUnit     as Tasty.HUnit
import qualified Text.Printf          as Printf
import qualified Turtle

parseDirectory :: FilePath
parseDirectory = "./dhall-lang/tests/parser"

binaryDecodeDirectory :: FilePath
binaryDecodeDirectory = "./dhall-lang/tests/binary-decode"

getTests :: IO TestTree
getTests = do
    let successFiles = Turtle.lstree (parseDirectory </> "success")

    successTests <-
        Test.Util.discover (Turtle.chars <* "A.dhall") shouldParse successFiles

    let failureFiles = Turtle.lstree (parseDirectory </> "failure")

    failureTests <-
        Test.Util.discover (Turtle.chars <> ".dhall") shouldNotParse failureFiles

    let binaryDecodeSuccessFiles =
            Turtle.lstree (binaryDecodeDirectory </> "success")

    binaryDecodeSuccessTests <-
        Test.Util.discover (Turtle.chars <* "A.dhallb") shouldDecode binaryDecodeSuccessFiles

    let binaryDecodeFailureFiles = Turtle.lstree (binaryDecodeDirectory </> "failure")

    binaryDecodeFailureTests <-
        Test.Util.discover (Turtle.chars <* ".dhallb") shouldNotDecode binaryDecodeFailureFiles

    let differentialFiles =
                Turtle.lstree "./dhall-lang/tests"
            <|> Turtle.lstree "./dhall-lang/Prelude"
            <|> Turtle.lstree "./benchmark/parser/examples"

    differentialTests <-
        Test.Util.discover (Turtle.chars <* ".dhall") parsersAgree differentialFiles

    let testTree =
            Tasty.testGroup "parser tests"
                [ successTests
                , failureTests
                , internalTests
                , Tasty.testGroup "happy and megaparsec agree"
                    [ differentialTests
                    , differentialSnippets
                    , stricterThanMegaparsec
                    , laxerThanMegaparsec
                    ]
                , binaryDecodeSuccessTests
                , binaryDecodeFailureTests
                ]

    return testTree

internalTests :: TestTree
internalTests =
    Tasty.testGroup "internal"
        [ notesInLetInLet
        , errorLocationTests
        , binderCategoryMatrix
        , binderExamples
        , fixedSymbolLabelExamples
        ]

errorLocationTests :: TestTree
errorLocationTests =
    Tasty.testGroup "error locations and hints"
        [ failsAtInnerMistake
            "#1592 application of malformed lambda"
            "a (\\(x:Natural) -> x)"
            ["unexpected '('"]
        , failsAtInnerMistake
            "#1592 list of malformed lambda"
            "[ \\(x:Natural) -> x ]"
            ["unexpected '['"]
        , failsAtInnerMistake
            "#2009 toMap without space"
            "foo (toMap{bar=\"baz\"})"
            ["unexpected '('"]
        , failsAtInnerMistake
            "#2605 leading zero in nested record"
            "[ { x = { y = 13 } }, { x = { y = 07 } }]"
            ["unexpected '{'"]
        , messageContains
            "#2605 leading zero message"
            "[ { x = { y = 13 } }, { x = { y = 07 } }]"
            "Natural literals cannot have leading zeros"
        , messageContains
            "leading zero in list message"
            "[07]"
            "Natural literals cannot have leading zeros"
        , messageContains
            "lambda missing space after ':'"
            "\\(x:Natural) -> x"
            "Whitespace is required after :"
        , messageContains
            "invalid escape sequence"
            "\"\\latex\""
            "Invalid escape sequence"
        , messageContains
            "invalid escape in Optional/fold argument"
            "Optional/fold Text optional Text (\\(text : Text) -> \"\\latexcommand{${text}}\") \"\""
            "Invalid escape sequence"
        , messageContains
            "missing comma in list"
            "[ \"a\", \"b\", \"c\", t\"d\" ]"
            "Missing ',' in list literal"
        , messageContains
            "missing comma in list argument"
            "List/length Text [ \"a\", \"b\", \"c\", t\"d\" ]"
            "Missing ',' in list literal"
        , messageContains
            "lambda record pattern is not a label"
            "\\({ pressed_channel : Integer, played_channel : Integer }) -> 1"
            "not a record pattern"
        , messageContains
            "lambda record pattern nested in record"
            "{ a = { b = { c = let mkIntervals = \\({ pressed_channel : Integer, played_channel : Integer  }) -> 1 in 2 } } }"
            "not a record pattern"
        , messageContains
            "keyword let as nested record label"
            "{ a = { let b = ({ c = let mkIntervals = \\({ pressed_channel : Integer, played_channel : Integer  }) -> 1 in 2 }) in 0 } }"
            "quote it as `let`"
        , messageContains
            "lambda record pattern inside let in record"
            "{ a = { x = let b = ({ c = let mkIntervals = \\({ pressed_channel : Integer, played_channel : Integer  }) -> 1 in 2 }) in 0 } }"
            "not a record pattern"
        , messageContains
            "lambda record pattern inside let"
            "{ x = let b = ({ c = let mkIntervals = \\({ pressed_channel : Integer, played_channel : Integer  }) -> 1 in 2 }) in 0 }"
            "not a record pattern"
        , messageContains
            "empty list in record without annotation"
            "{ a = \"\", b = [] }"
            "Empty list literal without annotation"
        , messageContains
            "bare Some missing argument"
            "Some"
            "argument to"
        , messageContains
            "merge empty record missing second argument"
            "merge {=}"
            "second argument to"
        , messageContains
            "#2009 toMap without space in parentheses"
            "(toMap{bar=\"baz\"})"
            "expecting expression or whitespace"
        , messageContains
            "#2035 missing comma in record completion"
            "foo bar::{a = 1 b = 2}"
            "Missing ',' in record literal"
        , messageContains
            "invalid escape in record field"
            "{ a = \"foo\", b = \"\\e\" }"
            "Invalid escape sequence"
        , messageContains
            "lambda missing body at eof"
            "\\(a : Type) ->"
            "expecting expression or whitespace"
        , messageContains
            "missing comma in record"
            "{ x = 1 y = 2 }"
            "Missing ',' in record literal"
        , messageContains
            "#2265 extra comma in record"
            "{ a = \"a\", b = { a = \"foo\",, } }"
            "Unexpected extra ',' in record literal"
        , failsAtInnerMistake
            "#2265 extra comma does not blame the outer field"
            "{ a = \"a\", b = { a = \"foo\",, } }"
            ["unexpected 'b'", "Missing ','"]
        , messageContains
            "#2402 assert field in record"
            "{ assert = 1 }"
            "quote it as `assert`"
        , messageContains
            "#2403 if field in record"
            "{ if = True }"
            "quote it as `if`"
        , messageContains
            "#2402 keyword field after comma"
            "{ a = 1, assert = 2 }"
            "quote it as `assert`"
        , quotedKeywordLabelParses
        , messageContains
            "#1654 annotating Some like a type"
            "Some : Bool -> Optional Bool"
            "Some is a constructor and cannot be annotated like a type"
        , messageContains
            "#1655 merge missing second argument"
            "merge { Foo = True }"
            "second argument to"
        , messageContains
            "#1655 merge missing second argument with newline"
            "merge { Foo = True }\n"
            "second argument to"
        , noFakeEmptyLine
            "#1655 merge missing second argument does not invent a line"
            "merge { Foo = True }\n"
        , messageContains
            "record type missing space after ':'"
            "{ x:Natural }"
            "Whitespace is required after :"
        , messageContains
            "annotation missing space after ':'"
            "x:Natural"
            "Whitespace is required after :"
        , noFakeEmptyLine
            "#2211 eof after newline"
            "\\(a : Type) -> \n"
        , failsAtInnerMistake
            "leading zero in list"
            "[07]"
            ["unexpected '['"]
        , failsAtInnerMistake
            "#1592 application of malformed number"
            "a (3f)"
            ["unexpected '('"]
        , messageContains
            "#1592 inner error in parenthesized argument"
            "a (3f)"
            "unexpected 'f'"
        , messageContains
            "lambda missing binder name before type"
            "\\(: Type) -> x"
            "Missing binder variable name"
        , messageContains
            "lambda empty binder"
            "\\() -> x"
            "Missing binder variable name"
        , messageContains
            "forall record pattern is not a binder"
            "forall ({ a : Type }) -> Type"
            "not a record pattern"
        , messageContains
            "colon instead of equal in record literal"
            "{ a = 1, b : 2 }"
            "Record literals use '='"
        , parsesSuccessfully
            "record-typed binder"
            "\\(x : { a : Type }) -> x"
        , parsesSuccessfully
            "empty record type"
            "{ }"
        ]

quotedKeywordLabelParses :: TestTree
quotedKeywordLabelParses =
    parsesSuccessfully "#2403 quoted assert is a valid label" "{ `assert` = 1 }"

parsesSuccessfully :: String -> Text -> TestTree
parsesSuccessfully name input =
    Tasty.HUnit.testCase name $ do
        case Parser.exprFromText name input of
            Left err ->
                Tasty.HUnit.assertFailure (show err)
            Right _ ->
                return ()

noFakeEmptyLine :: String -> Text -> TestTree
noFakeEmptyLine name input =
    Tasty.HUnit.testCase name $ do
        case Parser.exprFromText name input of
            Right _ ->
                Tasty.HUnit.assertFailure "Unexpected successful parse"
            Left err -> do
                let msg = show err
                Tasty.HUnit.assertBool
                    ("Parse error should not invent an empty line:\n" <> msg)
                    (not ("<empty line>" `List.isInfixOf` msg))

failsAtInnerMistake :: String -> Text -> [String] -> TestTree
failsAtInnerMistake name input bannedSubstrings =
    Tasty.HUnit.testCase name $ do
        case Parser.exprFromText name input of
            Right _ ->
                Tasty.HUnit.assertFailure "Unexpected successful parse"
            Left err -> do
                let msg = show err
                Monad.forM_ bannedSubstrings $ \banned ->
                    Tasty.HUnit.assertBool
                        ("Parse error should not blame the outer construct with "
                            <> show banned
                            <> ":\n"
                            <> msg)
                        (not (banned `List.isInfixOf` msg))

messageContains :: String -> Text -> String -> TestTree
messageContains name input expected =
    Tasty.HUnit.testCase name $ do
        case Parser.exprFromText name input of
            Right _ ->
                Tasty.HUnit.assertFailure "Unexpected successful parse"
            Left err -> do
                let msg = show err
                Tasty.HUnit.assertBool
                    ("Expected parse error to contain "
                        <> show expected
                        <> ":\n"
                        <> msg)
                    (expected `List.isInfixOf` msg)

notesInLetInLet :: TestTree
notesInLetInLet =
    Tasty.HUnit.testCase "Notes in let-in-let" $ do
        let code = "let x = 0 let y = 1 in let z = 2 in x"

        expression <- Core.throws (Parser.exprFromText mempty code)

        let simplifyNotes = Bifunctor.first Parser.srcText

        let expected =
                (Note code
                  (Let
                    (Binding
                      (Just " ")
                      "x"
                      (Just " ")
                      Nothing
                      (Just " ")
                      (Note "0 " (Note "0" (NaturalLit 0)))
                    )
                    -- This 'Let' isn't wrapped in a 'Note'!
                    (Let
                      (Binding
                        (Just " ")
                        "y"
                        (Just " ")
                        Nothing
                        (Just " ")
                        (Note "1 " (Note "1" (NaturalLit 1)))
                      )
                      (Note "let z = 2 in x"
                        (Let
                          (Binding
                            (Just " ")
                            "z"
                            (Just " ")
                            Nothing
                            (Just " ")
                            (Note "2 " (Note "2" (NaturalLit 2)))
                          )
                          (Note "x" (Var (V "x" 0)))
                        )
                      )
                    )
                  )
                )

        let msg = "Unexpected parse result"

        Tasty.HUnit.assertEqual msg expected (simplifyNotes expression)

binderCategoryMatrix :: TestTree
binderCategoryMatrix =
    Tasty.testGroup
        "binder category matrix"
        [ Tasty.testGroup "keywords"
            [ Tasty.HUnit.testCase "quoted keyword binders parse" $
                mapM_ assertParses quotedKeywordPrograms
            , Tasty.HUnit.testCase "unquoted keyword binders fail" $
                mapM_ assertFails unquotedKeywordPrograms
            ]
        , Tasty.testGroup "fixed symbols"
            [ Tasty.HUnit.testCase "unquoted fixed symbols fail" $
                mapM_ assertFails unquotedFixedSymbolPrograms
            , Tasty.HUnit.testCase "quoted fixed symbols fail" $
                mapM_ assertFails quotedFixedSymbolPrograms
            ]
        , Tasty.HUnit.testCase "function names bind quoted and unquoted" $
            mapM_ assertParses
                [ "let Natural/isZero = 1 in Natural/isZero"
                , "let `Natural/isZero` = 1 in `Natural/isZero`"
                ]
        ]
  where
    keywords =
        [ "if"
        , "then"
        , "else"
        , "let"
        , "in"
        , "using"
        , "missing"
        , "as"
        , "Infinity"
        , "NaN"
        , "merge"
        , "Some"
        , "toMap"
        , "assert"
        , "forall"
        , "with"
        ]

    fixedSymbols = HashSet.toList Core.fixedSymbolIdentifiers

    quotedKeywordPrograms =
        fmap (\k -> "let `" <> k <> "` = 1 in `" <> k <> "`") keywords

    unquotedKeywordPrograms =
        fmap (\k -> "let " <> k <> " = 1 in " <> k) keywords

    quotedFixedSymbolPrograms =
        fmap (\s -> "let `" <> s <> "` = 1 in `" <> s <> "`") fixedSymbols

    unquotedFixedSymbolPrograms =
        fmap (\s -> "let " <> s <> " = 1 in " <> s) fixedSymbols

    assertParses code =
        case Parser.exprFromText mempty code of
            Left err -> Tasty.HUnit.assertFailure ("Unexpected parse failure: " <> show err)
            Right _  -> pure ()

    assertFails code =
        case Parser.exprFromText mempty code of
            Left _  -> pure ()
            Right _ -> Tasty.HUnit.assertFailure "Unexpected successful parse"

-- Exact programs from the predefined-function binder rules, including
-- evaluation of the cases that are supposed to succeed.
binderExamples :: TestTree
binderExamples =
    Tasty.testGroup
        "binder examples"
        [ Tasty.HUnit.testCase "unquoted keyword merge fails" $
            assertFails "let merge = 123 in merge"
        , Tasty.HUnit.testCase "quoted keyword merge evaluates" $
            assertEvaluatesTo "let `merge` = 123 in `merge`" 123
        , Tasty.HUnit.testCase "quoted fixed symbol None fails" $
            assertFails "let `None` = 123 in `None`"
        , Tasty.HUnit.testCase "unquoted fixed symbol None fails" $
            assertFails "let None = 123 in None"
        , Tasty.HUnit.testCase "unquoted fixed symbol Type fails" $
            assertFails "let Type = 123 in Type"
        , Tasty.HUnit.testCase "quoted fixed symbol Type fails" $
            assertFails "let `Type` = 123 in `Type`"
        , Tasty.HUnit.testCase "unquoted function name evaluates" $
            assertEvaluatesTo "let Natural/isZero = 123 in Natural/isZero" 123
        , Tasty.HUnit.testCase "quoted function name evaluates" $
            assertEvaluatesTo "let `Natural/isZero` = 123 in `Natural/isZero`" 123
        , Tasty.HUnit.testCase "function name binder with quoted use evaluates" $
            assertEvaluatesTo "let Natural/isZero = 123 in `Natural/isZero`" 123
        ]
  where
    assertFails code =
        case Parser.exprFromText mempty code of
            Left _  -> pure ()
            Right _ -> Tasty.HUnit.assertFailure ("Unexpected successful parse: " <> Text.unpack code)

    assertEvaluatesTo code expected = do
        expression <- case Parser.exprFromText mempty code of
            Left err ->
                Tasty.HUnit.assertFailure ("Unexpected parse failure: " <> show err)
            Right parsed ->
                pure (Core.denote parsed :: Expr Void Import)

        Tasty.HUnit.assertEqual
            (Text.unpack code)
            (NaturalLit expected :: Expr Void Import)
            (Core.normalize expression)

-- Fixed symbols remain legal as record fields, selectors, and union labels.
fixedSymbolLabelExamples :: TestTree
fixedSymbolLabelExamples =
    Tasty.testGroup
        "fixed symbol field and union labels"
        [ Tasty.HUnit.testCase "record fields named Natural and Type type-check" $
            Test.Util.assertTypeChecks "let x = { Natural = 123, Type = Bool } in x"
        , Tasty.HUnit.testCase "select Natural field" $
            Test.Util.equivalent
                "let x = { Natural = 123, Type = Bool } in x.Natural"
                "123"
        , Tasty.HUnit.testCase "select Type field" $
            Test.Util.equivalent
                "let x = { Natural = 123, Type = Bool } in x.Type"
                "Bool"
        , Tasty.HUnit.testCase "union with None and Type alternatives type-checks" $
            Test.Util.assertTypeChecks "let a = < None | Type : Kind > in a"
        , Tasty.HUnit.testCase "union constructor Type applied to a Kind type-checks" $
            Test.Util.assertTypeChecks
                "let a = < None | Type : Kind > in a.Type (Type → Type)"
        ]

shouldParse :: Text -> TestTree
shouldParse path = do
    let expectedFailures = []

    let pathString = Text.unpack path

    Test.Util.testCase path expectedFailures $ do
        text <- Text.IO.readFile (pathString <> "A.dhall")

        encoded <- ByteString.Lazy.readFile (pathString <> "B.dhallb")

        expression <- case Parser.exprFromText mempty text of
            Left  exception  -> Tasty.HUnit.assertFailure (show exception)
            Right expression -> return expression

        let bytes = Binary.encodeExpression (Core.denote expression)

        let render =
                  concatMap (Printf.printf "%02x ")
                . ByteString.Lazy.unpack

        Monad.unless (encoded == bytes) $ do
            let message = "The expected CBOR representation doesn't match the actual one\n"
                          ++ "expected: " ++ render encoded ++ "\n but got: " ++ render bytes
                          ++ "\n expr: " ++ show (Core.denote expression :: Expr Void Import)

            Tasty.HUnit.assertFailure message


shouldNotParse :: Text -> TestTree
shouldNotParse path = do
    let expectedFailures = []

    let pathString = Text.unpack path

    Test.Util.testCase path expectedFailures (do
        bytes <- ByteString.readFile pathString

        case Text.Encoding.decodeUtf8' bytes of
            Left _ -> return ()
            Right text ->
                case Parser.exprFromText mempty text of
                    Left  _ -> return ()
                    Right _ -> Tasty.HUnit.assertFailure "Unexpected successful parse" )

shouldDecode :: Text -> TestTree
shouldDecode pathText = do
    let expectedFailures =
          [ {- Note that this test actually successfully decodes the value, but
               mistakenly decodes the value to `_` instead of `x`.  This is
               because the 55799 tag causes normal decoding to fail, so it falls
               back to treating the `"x"` as a version tag instead of a label.

               Either way, fixing 55799 decoding would cause this test to pass
               again.
            -}
            binaryDecodeDirectory </> "success/unit/SelfDescribeCBORX2"
          , binaryDecodeDirectory </> "success/unit/SelfDescribeCBORX3"
          ]

    let pathString = Text.unpack pathText

    Test.Util.testCase pathText expectedFailures (do
        bytes <- ByteString.Lazy.readFile (pathString <> "A.dhallb")

        decodedExpression <- case Binary.decodeExpression bytes of
            Left exception ->
                Tasty.HUnit.assertFailure (show exception)
            Right decodedExpression ->
                return decodedExpression

        text <- Text.IO.readFile (pathString <> "B.dhall")

        parsedExpression <- Core.throws (Parser.exprFromText mempty text)

        let strippedExpression :: Expr Void Import
            strippedExpression = Core.denote parsedExpression

        let message =
                "The decoded expression didn't match the parsed expression"

        Tasty.HUnit.assertEqual message strippedExpression decodedExpression )

shouldNotDecode :: Text -> TestTree
shouldNotDecode pathText = do
    let expectedFailures = []

    let pathString = Text.unpack pathText

    Test.Util.testCase pathText expectedFailures (do
        bytes <- ByteString.Lazy.readFile (pathString <> ".dhallb")

        case Binary.decodeExpression bytes :: Either Binary.DecodingFailure (Expr Void Import) of
            Left _ -> return ()
            Right _ -> Tasty.HUnit.assertFailure "Unexpected successful decode" )

-- | Compare the Happy and Megaparsec parsers on a test file
parsersAgree :: Text -> TestTree
parsersAgree path = do
    -- Megaparsec does not require whitespace after a let binding
    let expectedFailures =
            [ parseDirectory </> "failure/spacing/LetNoSpace4"
            ]

    let pathString = Text.unpack path <> ".dhall"

    Test.Util.testCase path expectedFailures $ do
        bytes <- ByteString.readFile pathString

        case Text.Encoding.decodeUtf8' bytes of
            Left _     -> return ()
            Right text -> assertParsersAgree pathString text

differentialSnippets :: TestTree
differentialSnippets =
    Tasty.testGroup "snippets"
        [ Tasty.HUnit.testCase (show snippet) (assertParsersAgree "(input)" snippet)
        | snippet <- snippets
        ]
  where
    snippets :: [Text]
    snippets =
        [ "{\ta\t=\t1\t,\tb\t=\t\"x\"\t}"
        , "let x = 1\r\nin  x\r\n"
        , "let x = 1\rin x"
        , "{- {- nested -} λ -} 1 {--} -- trailing"
        , "1 -- trailing comment without newline"
        , "-- header\r\n{- block -}\n\n  x"
        , "#!/usr/bin/env dhall\n#!second\n-- c\nx"
        , "\"a${\"b${c}d\"}e${ { x = 1 }.x }\""
        , "''\n  a''${b}${c}'''\n  ${ ''\n  inner\n  '' }\n  ''"
        , "''\r\n  a\r\n  b''"
        , "''\nx\t$y'z''"
        , "\"λ→😀 \\u{1F600}\\u00e9\\n\\\"\\$\\/\""
        , "\"\\u{0000000041}\""
        , "\"\\uD800\""
        , "\"\\u{110000}\""
        , "\"tab\tinside\""
        , "x@1 x @ 2 `x y`@3"
        , "https://example.com/a/b?c=d using ./headers sha256:0000000000000000000000000000000000000000000000000000000000000000 as Text"
        , "https://example.com/a using (toMap { a = \"b\" }) as Location"
        , "http"
        , "https"
        , "http://"
        , "https://a.com"
        , "https://a.com/"
        , "https://a.com/x/"
        , "https://a.com?q"
        , "https://a.com/?"
        , "https://a.com./x?a/b?c=%20&d=e"
        , "https://user:pa%20ss@a-b--c.example.com:8080/p%2Fq/r;s=t/@:!$&'*+=?x"
        , "https://u@h"
        , "https://a:b"
        , "https://[::1]:8080/a"
        , "https://[2001:db8::1:2:3:4]/"
        , "https://[1:2:3:4:5:6:7:8]/"
        , "https://[::ffff:192.168.0.1]/"
        , "https://[v1f.a:b]/"
        , "https://1.2.3.4/x"
        , "(https://a.com/x)"
        , "[https://a.com/x, ./y]"
        , "./\"a b\"/c ./a/\"\"/b"
        , "/\"x\" ~/.config/x ../../a/./b"
        , "./a/ b"
        , "./a.dhall sha256:0000000000000000000000000000000000000000000000000000000000000000"
        , "env:\"A\\\"B\\\\C\\a\\b\\f\\n\\r\\t\\v\""
        , "env:_A1 env:\"x\""
        , "env:FOO ? env:\"A\\nB\" ? ./a/b ? ../c ? ~/d ? /e ? missing as Bytes"
        , "env"
        , "sha256"
        , "1.5e10 + -0.0 + 1e-3 + 0.5 + 3 + +4 + -5 + 0x1F + 0b101 + -0xF + +0b1"
        , "1e400"
        , "007"
        , "1.foo"
        , "00.5"
        , "Infinity -Infinity NaN"
        , "2024-01-31 12:34:56.789 2024-01-31T12:34:56Z -05:00 2024-01-31t00:00:00+01:30"
        , "0x\"deadBEEF\" 0x\"\""
        , "merge x y : T"
        , "toMap x : T"
        , "merge x y z : T"
        , "Some x : T"
        , "[] : List Natural"
        , "[ , ] : List Natural"
        , "[ , 1, 2, ]"
        , "x with a.b = 1 with ? = 2 with Some.c = 3"
        , "x.{ a, b } x.{ , } x.{} x.(T) x.a.b.`c d`.Natural"
        , "{ a.b.c = 1, a.d = 2, e, Some, Natural }"
        , "{ = } { =, } { , = } { , } {} { , a : T, } { , a = 1, }"
        , "{ a = 1, a = 2 }"
        , "{ a : T, a : U }"
        , "< A | B : T | > < | A > < > < | >"
        , "< A | A >"
        , "T::{ a = 1 }.b"
        , "showConstructor x"
        , "let x : T = 1 let y = 2 in let z = 3 in x"
        , "λ(x : T) → ∀(y : U) → x"
        , "\\(x : T) -> forall (y : U) -> x"
        , "assert : a === b ≡ c"
        , "a // b ⫽ c /\\ d ∧ e //\\\\ f ⩓ g"
        , "a || b && c == d != e * f + g ++ h # i ? j === k"
        , "a ? b"
        , "a +b"
        , "a -> b → c"
        , "if a then b else c"
        , "(a)"
        , "( ( a ) ).b"
        , "f (g x) y"
        , "Natural/fold Natural/foo Natural/ Some/x if-x"
        , "{ if = 1 }"
        , "let x = 1 in"
        , "\"unterminated"
        , "{- unterminated"
        , "x\x0C"
        ]

-- | Inputs that the standard rejects but the Megaparsec parser accepts
stricterThanMegaparsec :: TestTree
stricterThanMegaparsec =
    Tasty.testGroup "rejected unlike Megaparsec"
        [ Tasty.HUnit.testCase (show snippet) $ do
            case Parser.megaparsecExprAndHeaderFromText "(input)" snippet of
                Left err -> Tasty.HUnit.assertFailure ("Megaparsec now rejects the input:\n" <> show err)
                Right _  -> return ()
            case Parser.exprFromText "(input)" snippet of
                Left _  -> return ()
                Right _ -> Tasty.HUnit.assertFailure "Unexpected successful parse"
        | snippet <- snippets
        ]
  where
    snippets :: [Text]
    snippets =
        [ "let x = 3let y = x in y"
        , "f []"
        , "[] + x"
        , "\"\xFFFF\""
        , "x {- \x07 -}"
        ]

{-| Inputs that the standard accepts but the Megaparsec parser rejects:
    Megaparsec commits to an IPv4 host before trying a domain name
-}
laxerThanMegaparsec :: TestTree
laxerThanMegaparsec =
    Tasty.testGroup "accepted unlike Megaparsec"
        [ Tasty.HUnit.testCase (show snippet) $ do
            case Parser.megaparsecExprAndHeaderFromText "(input)" snippet of
                Left _  -> return ()
                Right _ -> Tasty.HUnit.assertFailure "Megaparsec now accepts the input"
            case Parser.exprFromText "(input)" snippet of
                Left err -> Tasty.HUnit.assertFailure (show err)
                Right _  -> return ()
        | snippet <- snippets
        ]
  where
    snippets :: [Text]
    snippets =
        [ "https://1.2.3.400/x"
        , "https://1.2.3.4.5/x"
        ]

{-| The Happy parser must produce exactly the same expression as the
    Megaparsec parser, including every source span, and must reject the same
    inputs.
-}
assertParsersAgree :: String -> Text -> Tasty.HUnit.Assertion
assertParsersAgree pathString text =
    case ( Parser.happyExprAndHeaderFromText pathString text
         , Parser.megaparsecExprAndHeaderFromText pathString text
         ) of
        (Left _, Left _) ->
            return ()
        (Right _, Left err) ->
            Tasty.HUnit.assertFailure
                ("Only the Happy parser accepts the input:\n" <> show err)
        (Left err, Right _) ->
            Tasty.HUnit.assertFailure
                ("Only the Megaparsec parser accepts the input:\n" <> show err)
        (Right (Parser.Header h0, e0), Right (Parser.Header h1, e1)) -> do
            Tasty.HUnit.assertEqual "Headers differ" h1 h0
            Monad.unless (e0 == e1) $ do
                let s0 = show e0
                    s1 = show e1
                    n  = length (takeWhile id (zipWith (==) s0 s1))
                    context s = take 400 (drop (max 0 (n - 200)) s)
                Tasty.HUnit.assertFailure
                    (  "Expressions differ at character " <> show n
                    <> "\nhappy:      " <> context s0
                    <> "\nmegaparsec: " <> context s1
                    )
