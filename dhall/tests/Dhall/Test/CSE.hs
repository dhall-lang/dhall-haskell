{-# LANGUAGE OverloadedStrings #-}

module Dhall.Test.CSE where

import Data.Foldable (toList)
import Data.Text     (Text)
import Data.Void     (Void)
import Test.Tasty    (TestTree)

import qualified Data.Text                 as Text
import qualified Data.Text.IO              as Text.IO
import qualified Dhall.Bounded             as Bounded
import qualified Dhall.Core                as Core
import qualified Dhall.Parser              as Parser
import qualified Dhall.Pretty              as Pretty
import qualified Dhall.Test.Util           as Test.Util
import qualified Dhall.TypeCheck           as TypeCheck
import qualified Prettyprinter.Render.Text as Doc.Render.Text
import qualified Test.Tasty                as Tasty
import qualified Test.Tasty.HUnit          as Tasty.HUnit
import qualified Test.Tasty.QuickCheck     as QuickCheck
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
                , behaviorTests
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

format :: Core.Expr s Core.Import -> Text
format = formatUsing Pretty.Unicode

formatUsing :: Pretty.CharacterSet -> Core.Expr s Core.Import -> Text
formatUsing charset expr =
    let renotedExpr = Core.renote (Core.denote expr) :: Core.Expr Parser.Src Core.Import
        doc         = Pretty.prettyCharacterSet charset renotedExpr <> "\n"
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
        assertSameType denotedInput actualExpression

-- | CSE may add @let@s, but the type of a closed term stays the same.
assertSameType
    :: Core.Expr s Core.Import
    -> Core.Expr t Core.Import
    -> IO ()
assertSameType before after =
    case (TypeCheck.typeOf (close before), TypeCheck.typeOf (close after)) of
        (Right beforeType, Right afterType) ->
            Tasty.HUnit.assertBool "CSE changed the expression's type"
                (Core.judgmentallyEqual (Core.denote beforeType) (Core.denote afterType))
        (Left err, _) ->
            Tasty.HUnit.assertFailure ("original expression did not type-check: " <> show err)
        (_, Left err) ->
            Tasty.HUnit.assertFailure ("CSE result did not type-check: " <> show err)

behaviorTests :: TestTree
behaviorTests =
    Tasty.testGroup "behavior"
        [ Tasty.HUnit.testCase "union types are named _T" unionName
        , Tasty.HUnit.testCase "record types are named _T" recordTypeName
        , Tasty.HUnit.testCase "record literals stay _" recordLiteralName
        , Tasty.HUnit.testCase "function types are named _T" functionTypeName
        , Tasty.HUnit.testCase "List of a record type is named _T" listTypeName
        , Tasty.HUnit.testCase "a generated name does not capture an outer binder" noCapture
        , Tasty.HUnit.testCase "an import alternative is not lifted out of ?" importBoundary
        , Tasty.HUnit.testCase "duplicates inside one ? arm are still hoisted" insideAlternative
        , Tasty.HUnit.testCase "alpha-equivalent lambdas are not shared" noAlphaConversion
        , Tasty.HUnit.testCase "CSE can shrink a term under an output budget" cseShrinksPastOutputCap
        , Tasty.HUnit.testCase "a long text literal is hoisted" longText
        , Tasty.HUnit.testCase "a long bytes literal is hoisted" longBytes
        , Tasty.HUnit.testCase "a short text literal stays inline" shortText
        , Tasty.HUnit.testCase "a generated _ binding does not capture an outer binder" termCapture
        , Tasty.HUnit.testCase "an import fallback is not hoisted" importFallback
        , Tasty.HUnit.testCase "lambda binder names stay reconstructible" lambdaBinderIdentity
        , Tasty.HUnit.testCase "union payload labels stay reconstructible" unionPayloadIdentity
        , Tasty.HUnit.testCase "signed zeros stay distinct" signedZeroIdentity
        , Tasty.HUnit.testCase "nested bindings stay in dependency order" nestedBindingOrder
        , Tasty.HUnit.testCase "CSE does not grow the printed term" cseDoesNotGrow
        , Tasty.HUnit.testCase "the size gate uses the printed charset" charsetSizeGate
        , Tasty.HUnit.testCase "CSE output reparses and keeps its meaning" reparseMeaning
        , roundTripProperty
        ]

unionName :: IO ()
unionName = do
    actual <- cseOf "[ < A | B | C | D | E | F | G | H | I | J >.A, < A | B | C | D | E | F | G | H | I | J >.B ]"
    Tasty.HUnit.assertBool "expected a _T binding" (Text.isInfixOf "_T" (format actual))
    assertClosedType actual

recordTypeName :: IO ()
recordTypeName = do
    actual <- cseOf
        "[ { a = 0, b = 0, c = 0, d = 0, e = 0 } : { a : Natural, b : Natural, c : Natural, d : Natural, e : Natural }, { a = 1, b = 1, c = 1, d = 1, e = 1 } : { a : Natural, b : Natural, c : Natural, d : Natural, e : Natural } ]"
    Tasty.HUnit.assertBool "expected a _T binding" (Text.isInfixOf "let _T" (format actual))
    assertClosedType actual

recordLiteralName :: IO ()
recordLiteralName = do
    actual <- cseOf
        "let x = 1 in [ { a = x, b = x, c = x, d = x, e = x }, { a = x, b = x, c = x, d = x, e = x } ]"
    let rendered = format actual
    Tasty.HUnit.assertBool "expected a term binding" (Text.isInfixOf "let _1" rendered)
    Tasty.HUnit.assertBool "a record literal is not a type" (not (Text.isInfixOf "let _T" rendered))
    assertClosedType actual

functionTypeName :: IO ()
functionTypeName = do
    actual <- cseOf
        "[ \\(f : { a : Natural, b : Natural, c : Natural, d : Natural, e : Natural } -> Natural) -> f, \\(g : { a : Natural, b : Natural, c : Natural, d : Natural, e : Natural } -> Natural) -> g ]"
    Tasty.HUnit.assertBool "expected a _T binding" (Text.isInfixOf "_T" (format actual))
    assertClosedType actual

listTypeName :: IO ()
listTypeName = do
    -- Two empty lists share the whole term, which is not a type.  The
    -- @List { … }@ annotation has to appear on two different terms.
    actual <- cseOf
        "[ \\(x : List { a : Natural, b : Natural, c : Natural, d : Natural, e : Natural }) -> x, \\(y : List { a : Natural, b : Natural, c : Natural, d : Natural, e : Natural }) -> y ]"
    Tasty.HUnit.assertBool "expected a _T binding" (Text.isInfixOf "_T" (format actual))
    assertClosedType actual

noCapture :: IO ()
noCapture = do
    let source =
            "\\(_T1 : Natural) -> { a = < A | B | C | D | E | F | G | H | I | J >, b = < A | B | C | D | E | F | G | H | I | J >, f = \\(x : Natural) -> _T1 }"
    (before, after) <- csePair source
    assertSameType before after
    Tasty.HUnit.assertBool "CSE changed the expression's meaning"
        (Core.judgmentallyEqual (Core.denote before) (Core.denote after))
    Tasty.HUnit.assertBool "the outer binder was reused" $
        not (Text.isInfixOf "let _T1" (format after))
    -- Capture would type-check the whole term (both sides become Type) while
    -- turning `f` into a Natural.  Project the field after substituting the
    -- outer binder so that regression is visible.
    let projected =
            Core.Field
                (Core.App after (Core.NaturalLit 0))
                (Core.makeFieldSelection "f")
    (_, expectedType) <-
        Core.throws (Parser.exprAndHeaderFromText mempty "Natural -> Natural")
    case TypeCheck.typeOf (close projected) of
        Right typ
            | Core.judgmentallyEqual (Core.denote typ) (Core.denote (close expectedType)) ->
                return ()
        Right typ ->
            Tasty.HUnit.assertFailure
                ("f should have type Natural → Natural, got:\n" <> Text.unpack (Core.pretty typ))
        Left err ->
            Tasty.HUnit.assertFailure (show err)

noAlphaConversion :: IO ()
noAlphaConversion = do
    let source =
            "[ \\(x : Natural) -> { a = x, b = x, c = x, d = x, e = x }, \\(y : Natural) -> { a = y, b = y, c = y, d = y, e = y } ]"
    (before, after) <- csePair source
    Tasty.HUnit.assertEqual
        "structurally different binders must not share a let"
        (format before)
        (format after)
    assertSameType before after

cseShrinksPastOutputCap :: IO ()
cseShrinksPastOutputCap = do
    (_, parsed) <- Core.throws (Parser.exprAndHeaderFromText mempty source)
    let denoted = Core.denote parsed
        display expr =
            Pretty.prettyCharacterSet Pretty.Unicode
                (Core.renote expr :: Core.Expr Parser.Src Core.Import)
        without = display denoted
        compacted = display (Core.cse Core.defaultCSEOptions denoted)
        render doc = case Bounded.prettyBounded maxBound doc of
            Bounded.Complete text ->
                text
            Bounded.Truncated text ->
                text
        fullWithout = render without
        fullCompacted = render compacted
        budget = (Text.length fullCompacted + Text.length fullWithout) `div` 2
    Tasty.HUnit.assertBool
        ("CSE should shrink the document: "
            <> show (Text.length fullCompacted)
            <> " vs "
            <> show (Text.length fullWithout))
        (Text.length fullCompacted < Text.length fullWithout)
    case Bounded.prettyBounded budget without of
        Bounded.Truncated _ ->
            return ()
        Bounded.Complete _ ->
            Tasty.HUnit.assertFailure "expected the uncompacted term to exceed the budget"
    case Bounded.prettyBounded budget compacted of
        Bounded.Complete _ ->
            return ()
        Bounded.Truncated text ->
            Tasty.HUnit.assertFailure
                ("CSE should fit under the budget, got: " <> Text.unpack text)
  where
    source =
        "[ < A | B | C | D | E | F | G | H | I | J >.A, < A | B | C | D | E | F | G | H | I | J >.B ]"

longText :: IO ()
longText = do
    let chunk = Text.replicate 30 "ab"
        source = "[ \"" <> chunk <> "\", \"" <> chunk <> "\" ]"
    (before, after) <- csePair source
    Tasty.HUnit.assertBool "expected a binding" (Text.isInfixOf "let _1" (format after))
    assertSameType before after

longBytes :: IO ()
longBytes = do
    let hex = Text.replicate 40 "aa"
        source = "[ 0x\"" <> hex <> "\", 0x\"" <> hex <> "\" ]"
    (before, after) <- csePair source
    Tasty.HUnit.assertBool "expected a binding" (Text.isInfixOf "let _1" (format after))
    assertSameType before after

shortText :: IO ()
shortText = do
    actual <- cseOf "[ \"ab\", \"ab\" ]"
    Tasty.HUnit.assertBool "a two-character literal should stay inline" $
        not (Text.isInfixOf "let " (format actual))

termCapture :: IO ()
termCapture = do
    let source =
            "\\(_1 : Natural) -> { a = [ _1, _1, _1, _1, _1 ], b = [ _1, _1, _1, _1, _1 ], f = \\(x : Natural) -> _1 }"
    (before, after) <- csePair source
    assertSameType before after
    Tasty.HUnit.assertBool "CSE changed the expression's meaning"
        (Core.judgmentallyEqual (Core.denote before) (Core.denote after))
    Tasty.HUnit.assertBool "the outer binder was reused" $
        let rendered = format after
        in not (Text.isInfixOf "let _1 =" rendered || Text.isInfixOf "let _1\n" rendered)
    let projected =
            Core.Field
                (Core.App after (Core.NaturalLit 0))
                (Core.makeFieldSelection "f")
    (_, expectedType) <-
        Core.throws (Parser.exprAndHeaderFromText mempty "Natural -> Natural")
    case TypeCheck.typeOf (close projected) of
        Right typ
            | Core.judgmentallyEqual (Core.denote typ) (Core.denote (close expectedType)) ->
                return ()
        Right typ ->
            Tasty.HUnit.assertFailure
                ("f should have type Natural → Natural, got:\n" <> Text.unpack (Core.pretty typ))
        Left err ->
            Tasty.HUnit.assertFailure (show err)

importFallback :: IO ()
importFallback = do
    actual <- cseOf "[ 1 ? (missing + 1), 2 ? (missing + 1) ]"
    case actual of
        Core.ListLit _ items
            | length (toList items) == 2
            , all isImportAlt (toList items) ->
                return ()
        _ ->
            Tasty.HUnit.assertFailure
                ("expected each fallback to stay in place, got:\n" <> Text.unpack (format actual))

isImportAlt :: Core.Expr s a -> Bool
isImportAlt (Core.Note _ expr) =
    isImportAlt expr
isImportAlt (Core.ImportAlt _ _) =
    True
isImportAlt _ =
    False

importBoundary :: IO ()
importBoundary = do
    actual <- cseOf "[ None ? < A | B | C | D | E | F | G | H | I | J >, None ? < A | B | C | D | E | F | G | H | I | J > ]"
    case actual of
        Core.ListLit _ items
            | length (toList items) == 2
            , all isAlternative (toList items) ->
                return ()
        _ ->
            Tasty.HUnit.assertFailure
                ("expected both alternatives to keep the union, got:\n" <> Text.unpack (format actual))

insideAlternative :: IO ()
insideAlternative = do
    actual <- cseOf "None ? [ < A | B | C | D | E | F | G | H | I | J >, < A | B | C | D | E | F | G | H | I | J > ]"
    case actual of
        Core.ImportAlt _ (Core.Let _ _) ->
            return ()
        _ ->
            Tasty.HUnit.assertFailure
                ("expected the union to be hoisted inside the alternative, got:\n" <> Text.unpack (format actual))

isAlternative :: Core.Expr s a -> Bool
isAlternative (Core.ImportAlt _ right) =
    containsUnion right
isAlternative _ =
    False

containsUnion :: Core.Expr s a -> Bool
containsUnion (Core.Union _) =
    True
containsUnion (Core.Note _ expr) =
    containsUnion expr
containsUnion (Core.Let _ expr) =
    containsUnion expr
containsUnion _ =
    False

close :: Core.Expr s Core.Import -> Core.Expr Parser.Src Void
close expr =
    case traverse (\_ -> Left ("import" :: String)) (Core.renote (Core.denote expr) :: Core.Expr Parser.Src Core.Import) of
        Right closed ->
            closed
        Left _ ->
            error "CSE test expression still contains an import"

cseOf :: Text -> IO (Core.Expr Parser.Src Core.Import)
cseOf source = do
    (_, after) <- csePair source
    return after

csePair
    :: Text
    -> IO (Core.Expr Parser.Src Core.Import, Core.Expr Parser.Src Core.Import)
csePair source = do
    (_, parsed) <- Core.throws (Parser.exprAndHeaderFromText mempty source)
    let denoted = Core.denote parsed
        actual = Core.renote (Core.cse Core.defaultCSEOptions denoted)
    return (parsed, actual)

assertClosedType :: Core.Expr s Core.Import -> IO ()
assertClosedType expr =
    case TypeCheck.typeOf (close expr) of
        Right _ ->
            return ()
        Left err ->
            Tasty.HUnit.assertFailure (show err)

lambdaBinderIdentity :: IO ()
lambdaBinderIdentity = do
    let source =
            "λ(x : Bool) → { a = λ(x : Natural) → x, b = λ(y : Natural) → x }"
    (before, after) <- csePair source
    Tasty.HUnit.assertBool "CSE changed the expression's meaning"
        (Core.judgmentallyEqual (Core.denote before) (Core.denote after))
    Tasty.HUnit.assertBool "the inner y binder was rewritten"
        (Text.isInfixOf "λ(y : Natural)" (format after) || Text.isInfixOf "\\(y : Natural)" (format after))
    assertSameType before after
    assertReparses after

unionPayloadIdentity :: IO ()
unionPayloadIdentity = do
    let source =
            "{ left = < A : Natural | B >, right = < A | B : Natural > }"
    (before, after) <- csePair source
    Tasty.HUnit.assertBool "CSE changed the expression's meaning"
        (Core.judgmentallyEqual (Core.denote before) (Core.denote after))
    let rendered = format after
    Tasty.HUnit.assertBool "the first union lost its payload label"
        (Text.isInfixOf "A : Natural" rendered)
    Tasty.HUnit.assertBool "the second union lost its payload label"
        (Text.isInfixOf "B : Natural" rendered)
    Tasty.HUnit.assertBool "the two unions became identical"
        (not (Text.isInfixOf "left = < A | B : Natural >" rendered))
    assertSameType before after
    assertReparses after

signedZeroIdentity :: IO ()
signedZeroIdentity = do
    let source = "[ +0.0, -0.0 ]"
    (before, after) <- csePair source
    Tasty.HUnit.assertBool "CSE changed the expression's meaning"
        (Core.judgmentallyEqual (Core.denote before) (Core.denote after))
    let rendered = format after
    Tasty.HUnit.assertBool ("negative zero disappeared:\n" <> Text.unpack rendered)
        (Text.isInfixOf "-0.0" rendered)
    Tasty.HUnit.assertBool ("signed zeros were collapsed:\n" <> Text.unpack rendered)
        (not (Text.isInfixOf "[ +0.0, +0.0 ]" rendered || Text.isInfixOf "[ 0.0, 0.0 ]" rendered))
    assertSameType before after
    assertReparses after

nestedBindingOrder :: IO ()
nestedBindingOrder = do
    -- Two repeated nested records, their text field also used alone, and two
    -- copies of a second slightly longer text.  A non-transitive size order
    -- can emit a generated name before the binding it depends on.
    let chunk = "abcdefghijklmn"
        longer = "abcdefghijklmnop"
        nested = "{ chunk = \"" <> chunk <> "\", flag = True }"
        source =
            "{ a = "
                <> nested
                <> ", b = "
                <> nested
                <> ", c = \""
                <> chunk
                <> "\", d = \""
                <> longer
                <> "\", e = \""
                <> longer
                <> "\" }"
    (before, after) <- csePair source
    Tasty.HUnit.assertBool "CSE changed the expression's meaning"
        (Core.judgmentallyEqual (Core.denote before) (Core.denote after))
    assertSameType before after
    assertReparses after
    case TypeCheck.typeOf (close after) of
        Right _ ->
            return ()
        Left err ->
            Tasty.HUnit.assertFailure
                ("CSE produced an unbound generated name:\n" <> show err <> "\n" <> Text.unpack (format after))

cseDoesNotGrow :: IO ()
cseDoesNotGrow = do
    let source = "[ \"abcdefghijklmn\", \"abcdefghijklmn\" ]"
    (before, after) <- csePair source
    Tasty.HUnit.assertBool "CSE grew the printed term"
        (Bounded.utf8Bytes (format after) <= Bounded.utf8Bytes (format before))

charsetSizeGate :: IO ()
charsetSizeGate = do
    let source = "\\(abcdefghij : { a : Natural }) -> \\(xyz : { b : Bool }) -> "
            <> "[ abcdefghij /\\ xyz, abcdefghij /\\ xyz ]"
    (_, before) <- Core.throws (Parser.exprAndHeaderFromText mempty source)
    let options = Just Core.defaultCSEOptions
        unicode = Core.prettyWithCSEUsing Pretty.Unicode options before
        ascii = Core.prettyWithCSEUsing Pretty.ASCII options before
        size charset = Bounded.utf8Bytes . formatUsing charset
    -- The rewrite saves a UTF-8 byte in Unicode, but is a tie in ASCII.
    Tasty.HUnit.assertBool "the rewrite should save bytes in Unicode"
        (size Pretty.Unicode unicode < size Pretty.Unicode before)
    Tasty.HUnit.assertEqual "the rewrite should tie in ASCII"
        (size Pretty.ASCII before) (size Pretty.ASCII unicode)
    Tasty.HUnit.assertEqual "a tie should keep the original ASCII output"
        (formatUsing Pretty.ASCII before) (formatUsing Pretty.ASCII ascii)
    assertReparses unicode

reparseMeaning :: IO ()
reparseMeaning = do
    let source =
            "λ(x : Bool) → { a = λ(x : Natural) → x, b = λ(y : Natural) → x, z = [ +0.0, -0.0 ] }"
    (_, after) <- csePair source
    assertReparses after

roundTripProperty :: TestTree
roundTripProperty =
    QuickCheck.testProperty "rendered CSE retains type and meaning in either charset" $
        QuickCheck.forAll sources $ \source -> QuickCheck.ioProperty $ do
            (_, before) <- Core.throws (Parser.exprAndHeaderFromText mempty source)
            mapM_ (check before) [Pretty.ASCII, Pretty.Unicode]
            return True
  where
    sources = do
        n <- QuickCheck.chooseInt (2, 6)
        width <- QuickCheck.chooseInt (8, 40)
        letter <- QuickCheck.elements ["a", "é", "界"]
        let chunk = "\"" <> Text.replicate width letter <> "\""
            row = "{ chunk = " <> chunk <> ", outer = x }"
        return
            ( "λ(x : Bool) → { scope = λ(x : Natural) → x, outer = λ(y : Natural) → x"
            <> ", rows = [ " <> Text.intercalate ", " (replicate n row) <> " ]"
            <> ", chunk = " <> chunk
            <> ", left = < A : Natural | B >, right = < A | B : Natural >"
            <> ", zeros = [ +0.0, -0.0 ] }"
            )

    check before charset = do
        let after = Core.prettyWithCSEUsing charset (Just Core.defaultCSEOptions) before
            rendered = formatUsing charset after
        (_, reparsed) <- Core.throws (Parser.exprAndHeaderFromText mempty rendered)
        assertSameType before reparsed
        Tasty.HUnit.assertBool ("CSE changed the meaning of:\n" <> Text.unpack rendered)
            (Core.judgmentallyEqual (Core.denote before) (Core.denote reparsed))
        Tasty.HUnit.assertBool "CSE grew the output in the selected charset"
            (Bounded.utf8Bytes rendered <= Bounded.utf8Bytes (formatUsing charset before))

assertReparses :: Core.Expr s Core.Import -> IO ()
assertReparses expr = do
    let rendered = format expr
    (_, parsed) <- Core.throws (Parser.exprAndHeaderFromText mempty rendered)
    Tasty.HUnit.assertBool "reparsed CSE output changed meaning"
        (Core.judgmentallyEqual (Core.denote expr) (Core.denote parsed))
    assertSameType expr parsed
