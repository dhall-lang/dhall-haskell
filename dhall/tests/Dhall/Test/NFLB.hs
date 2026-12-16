{-# LANGUAGE OverloadedStrings #-}

module Dhall.Test.NFLB
    ( tests
    ) where

import Data.Text     (Text)
import Dhall.Core    (Expr (..))
import Test.Tasty    (TestTree)

import qualified Data.Text                 as Text
import qualified Dhall.Core                as Core
import qualified Dhall.Parser              as Parser
import qualified Dhall.Pretty              as Pretty
import qualified Lens.Micro                as Lens
import qualified Prettyprinter.Render.Text as Doc.Render.Text
import qualified Test.Tasty                as Tasty
import qualified Test.Tasty.HUnit          as Tasty.HUnit

tests :: TestTree
tests =
    Tasty.testGroup "NFLB"
        [ catalog
        , fastAgrees
        , boundedTower
        , boundedMulti
        , inertFold
        ]

catalog :: TestTree
catalog =
    Tasty.testGroup "catalog"
        [ same "S1" ["[ [0, 1], [0, 1] ]"] "let p = [0, 1] in [p, p]"
        , same "S2" ["[ [1, 1], [1, 1] ]"] "let n = 1 in [ [n, n], [n, n] ]"
        , same "S3a" ["[1, 1, 1]"] "[1, 1, 1]"
        , same "S3b" ["[1, 1, 1, 1]"] "let n = 1 in [n, n, n, n]"
        , same "S4a" ["[ λ(z : Natural) → z, λ(z : Natural) → z ]"]
            "[ λ(z : Natural) → z, λ(z : Natural) → z ]"
        , same "S4b"
            ["[ λ(z : Natural) → z, λ(z : Natural) → z, λ(z : Natural) → z ]"]
            "let id = λ(z : Natural) → z in [id, id, id]"
        , same "S5" ["λ(x : Natural) → [0, 1, 2, 3]"]
            "λ(x : Natural) → [0, 1, 2, 3]"
        , same "S6" ["let t = [0, 1] in [t]"] "[ [0, 1] ]"
        , same "S7" ["let t = [0, 1] in [t, t]"] "let p = [0, 1] in [p, p]"
        , same "S8a" ["let t = 1 + 1 in [t, t]"] "[2, 2]"
        , same "S8b" ["let t = 1 + 1 in [t, t, t]"] "let n = 2 in [n, n, n]"
        , same "S9" ["let t = [0, 1] in if True then [t, t] else [t]"]
            "let p = [0, 1] in [p, p]"
        , same "S10" ["let p = [0, 1] in [p, p] # [ [0, 1] ]"]
            "let p = [0, 1] in [p, p, p]"
        , same "S11" ["λ(x : Natural) → [ \"hello\", \"hello\" ]"]
            "let s = \"hello\" in λ(x : Natural) → [s, s]"
        , same "S11b" ["λ(x : Natural) → [ \"hello\" ]"]
            "λ(x : Natural) → [ \"hello\" ]"
        , same "S12"
            [ "[ λ(x : Natural) → [ [x, 0, 1], [x, 0, 1] ]"
                <> ", λ(x : Natural) → [ [x, 0, 1], [x, 0, 1], 2 ] ]"
            ]
            ( "let z = 0 let o = 1 in [ λ(x : Natural) → let t = [x, z, o] in [t, t]"
                <> ", λ(x : Natural) → let t = [x, z, o] in [t, t, 2] ]"
            )
        , same "S13"
            ["λ(x : Natural) → [ [x, 0, 1], λ(x : Natural) → [x, 0, 1] ]"]
            "λ(x : Natural) → [ [x, 0, 1], λ(x : Natural) → [x, 0, 1] ]"
        , same "S14"
            [ "[ λ(x : Natural) → [ [x, 0, 1], [x, 0, 1] ]"
                <> ", λ(y : Natural) → [ [y, 0, 1], [y, 0, 1] ] ]"
            ]
            ( "let z = 0 let o = 1 "
                <> "let f = λ(x : Natural) → let t = [x, z, o] in [t, t] in [f, f]"
            )
        , same "S15"
            ["λ(x : Natural) → [ [ [0, 1], x, 2 ], [ [0, 1], x, 2 ] ]"]
            "let p = [0, 1]\n\
            \in  λ(x : Natural) → let q = [p, x, 2] in [q, q]"
        , same "S16"
            ["[ [ [0, 1], 2 ], [0, 1], [ [0, 1], 2 ] ]"]
            "let p = [0, 1]\n\
            \let q = [p, 2]\n\
            \in  [q, p, q]"
        , same "S17"
            ["[ [2, 3], [0, 1], [2, 3], [0, 1] ]"]
            "let a = [2, 3]\n\
            \let b = [0, 1]\n\
            \in  [a, b, a, b]"
        , same "S18"
            [ "[ { x : Natural, y : Natural } → [0, 1]"
                <> ", { x : Natural, y : Natural } → [0, 1] ]"
            ]
            ( "let p = [0, 1] "
                <> "let f = { x : Natural, y : Natural } → p in [f, f]"
            )
        , same "S19" ["let p = [0, 1] in { a = p, b = p }"]
            "let p = [0, 1] in { a = p, b = p }"
        , same "S20" ["let r = { a = [0, 1], b = [0, 1] } in r.a"] "[0, 1]"
        , same "S21" ["let t = [0, 1] in 2"] "2"
        , same "S22" ["[ 0x\"ffffff\", 0x\"ffffff\" ]"]
            "let b = 0x\"ffffff\" in [b, b]"
        , same "S22b" ["[ 0x\"ffff\", 0x\"ffff\" ]"] "[ 0x\"ffff\", 0x\"ffff\" ]"
        , same "S23"
            [ "[ λ(x : Natural) → λ(y : Natural) → x"
                <> ", λ(x : Natural) → λ(y : Natural) → y ]"
            ]
            ( "[ λ(x : Natural) → λ(y : Natural) → x"
                <> ", λ(x : Natural) → λ(y : Natural) → y ]"
            )
        , same "S23pi"
            [ "[ ∀(a : Type) → ∀(list : Type) → a → list → list"
                <> ", ∀(a : Type) → ∀(list : Type) → list → a → list ]"
            ]
            ( "[ ∀(a : Type) → ∀(list : Type) → a → list → list"
                <> ", ∀(a : Type) → ∀(list : Type) → list → a → list ]"
            )
        , same "Sfree" ["[ [x, 0, 1], [x, 0, 1] ]"]
            "let p = [x, 0, 1] in [p, p]"
        , same "D0" ["[0.0, 0.0]"] "let d = 0.0 in [d, d]"
        , same "N1" ["[True, True]"] "[True, True]"
        , same "N2" ["λ(x : Natural) → [x + x, x + x]"]
            "λ(x : Natural) → [x + x, x + x]"
        , same "N3" ["λ(x : Natural) → (λ(y : Natural) → y) x"]
            "λ(x : Natural) → x"
        , same "T1"
            [ "let f = " <> stepLong <> " in λ(x : Natural) → f (f x)"
            , "let many_f = λ(f : Natural → Natural) → λ(x : Natural) → f (f x) "
                <> "let f = " <> stepLong <> " in many_f f"
            , "λ(x : Natural) → " <> tower ["4", "5", "6", "7", "8", "9"] 2 "x"
            ]
            ( "let n4 = 4 let n5 = 5 let n6 = 6 let n7 = 7 let n8 = 8 let n9 = 9 "
                <> "let step = λ(y : Natural) → (((((y + n4) + n5) + n6) + n7) + n8) + n9 "
                <> "in λ(x : Natural) → step (step x)"
            )
        , same "T2"
            ["let f = " <> stepShort <> " in λ(x : Natural) → f (f x)"]
            ( "let n4 = 4 let n5 = 5 let n6 = 6 let n7 = 7 in λ(x : Natural) → "
                <> "(((((((x + n4) + n5) + n6) + n7) + n4) + n5) + n6) + n7"
            )
        , same "T3"
            [ "let f = " <> stepShort <> " in λ(x : Natural) → f (f (f x))"
            , "let many_f = λ(f : Natural → Natural) → λ(x : Natural) → f (f (f x)) "
                <> "let f = " <> stepShort <> " in many_f f"
            , "λ(x : Natural) → " <> tower ["4", "5", "6", "7"] 3 "x"
            ]
            ( "let n4 = 4 let n5 = 5 let n6 = 6 let n7 = 7 "
                <> "let step = λ(y : Natural) → (((y + n4) + n5) + n6) + n7 "
                <> "in λ(x : Natural) → step (step (step x))"
            )
        , same "T4"
            ["let f = λ(y : Natural) → 0 in λ(x : Natural) → f (f (f x))"]
            "λ(x : Natural) → 0"
        , same "T5"
            ["let f = λ(y : Natural) → y in λ(x : Natural) → f (f (f x))"]
            "λ(x : Natural) → x"
        , same "T6"
            ["let f = " <> stepLong <> " in λ(x : Natural) → f x"]
            "λ(x : Natural) → (((((x + 4) + 5) + 6) + 7) + 8) + 9"
        , same "T7"
            ["let f = " <> stepShort <> " in λ(x : Natural) → f (f (f (x + 8)))"]
            ( "let n4 = 4 let n5 = 5 let n6 = 6 let n7 = 7 "
                <> "let step = λ(y : Natural) → (((y + n4) + n5) + n6) + n7 "
                <> "in λ(x : Natural) → step (step (step (x + 8)))"
            )
        , same "T8"
            ["let f = λ(y : Natural) → (y + y) + 4 in λ(x : Natural) → f (f (f x))"]
            "let four = 4 let f = λ(y : Natural) → (y + y) + four in λ(x : Natural) → f (f (f x))"
        , same "T8n2"
            ["let f = λ(y : Natural) → (y + y) + 4 in λ(x : Natural) → f (f x)"]
            "let four = 4 in λ(x : Natural) → let t = (x + x) + four in (t + t) + four"
        , same "T9"
            [ "λ(z : Natural) → let f = λ(y : Natural) → (((y + 4) + 5) + 6) + z "
                <> "in λ(x : Natural) → f (f (f x))"
            ]
            ( "let n4 = 4 let n5 = 5 let n6 = 6 in λ(z : Natural) → "
                <> "let step = λ(y : Natural) → (((y + n4) + n5) + n6) + z "
                <> "in λ(x : Natural) → step (step (step x))"
            )
        , same "T10"
            [ "λ(x : Natural) → (λ(y : Natural) → y + 4) ((λ(y : Natural) → y + 5) ((λ(y : Natural) → y + 6) x))"
            ]
            "λ(x : Natural) → (((x + 6) + 5) + 4)"
        , same "T11"
            ["let f = λ(y : Natural) → y + 0 in λ(x : Natural) → f (f x)"]
            "λ(x : Natural) → x"
        , same "T12a"
            [ "λ(x : Natural) → [ [0, 1], let f = " <> stepLong
                <> " in f (f x), [0, 1] ]"
            ]
            ( "let p = [0, 1]\n\
              \let n4 = 4\n\
              \let n5 = 5\n\
              \let n6 = 6\n\
              \let n7 = 7\n\
              \let n8 = 8\n\
              \let n9 = 9\n\
              \let step = λ(y : Natural) → (((((y + n4) + n5) + n6) + n7) + n8) + n9\n\
              \in  λ(x : Natural) → [p, step (step x), p]"
            )
        , same "T12b"
            [ "λ(x : Natural) → [ let f = " <> stepLong
                <> " in f (f x), [0, 1], [0, 1] ]"
            ]
            ( "let n4 = 4\n\
              \let n5 = 5\n\
              \let n6 = 6\n\
              \let n7 = 7\n\
              \let n8 = 8\n\
              \let n9 = 9\n\
              \let step = λ(y : Natural) → (((((y + n4) + n5) + n6) + n7) + n8) + n9\n\
              \let p = [0, 1]\n\
              \in  λ(x : Natural) → [step (step x), p, p]"
            )
        , roundTrip "M2plus" (multi "Natural" "λ(y : Natural) → y + y" 2)
        , roundTrip "M3plus" (multi "Natural" "λ(y : Natural) → y + y" 3)
        , roundTrip "M2list" (multi "List Natural" "λ(y : List Natural) → y # y" 2)
        , roundTrip "M3list" (multi "List Natural" "λ(y : List Natural) → y # y" 3)
        , roundTrip "M2text" (multi "Text" "λ(y : Text) → y ++ y" 2)
        , roundTrip "M3text" (multi "Text" "λ(y : Text) → y ++ y" 3)
        ]

fastAgrees :: TestTree
fastAgrees =
    Tasty.testGroup "fast path agrees on small towers"
        [ agree "long n=2" 2 stepLong
        , agree "short n=2" 2 stepShort
        , agree "short n=3" 3 stepShort
        , agree "short n=4" 4 stepShort
        , agreeBinders
        , agreeSeed "multi plus n=2" 2 "λ(y : Natural) → y + y" "x"
        , agreeSeed "multi plus n=3" 3 "λ(y : Natural) → y + y" "x"
        , agreeSeed "multi list n=2" 2 "λ(y : List Natural) → y # y" "x"
        , agreeSeed "multi list n=3" 3 "λ(y : List Natural) → y # y" "x"
        ]

-- | large2's step: @if@ / @Natural/isZero@ must stay one frame, not a tree.
inertFold :: TestTree
inertFold = Tasty.HUnit.testCase "inert Natural/fold stays one frame" $ do
    let src =
            "λ(p : Natural) →\
            \  let h = λ(x : Natural) → λ(b : Bool) → if b then x else x + 1\
            \  let k =\
            \        λ(x : Natural) →\
            \          if Natural/isZero x\
            \          then h x (Natural/isZero x)\
            \          else h (x + 1) (Natural/isZero x)\
            \  in  Natural/fold 7 Natural k p"
    parsed <- parseExpr src
    let out = Core.normalize parsed
        size = nodeCount out
        beta = Core.normalizeBeta (Core.stripLets (Core.denote out))
        betaSrc = Core.normalizeBeta parsed
    Tasty.HUnit.assertBool
        ("inert fold has " ++ show size ++ " nodes")
        (size < 200 && hasLet out)
    Tasty.HUnit.assertEqual "beta" (alphaText betaSrc) (alphaText beta)

boundedTower :: TestTree
boundedTower = Tasty.HUnit.testCase "bounded tower stays compact" $ do
    let depth = 40
        width = 500
        lits = map (\i -> Text.pack (show ((i `mod` 17) + 4))) [1 .. width]
        body = "λ(y : Natural) → " <> frame lits "y"
        src = "let f = " <> body <> " in λ(x : Natural) → " <> spine depth
    staysCompact "single hole" (width * 3 + depth + 200) src

-- Depth 40 of a multi-hole frame. The expanded tree is exponential, so this
-- compares against the compact source and not against the oracle.
boundedMulti :: TestTree
boundedMulti =
    Tasty.testGroup "bounded multi-hole tower stays compact"
        [ compactCase
            "plus"
            400
            ("let f = λ(y : Natural) → y + y in λ(x : Natural) → " <> spine 40)
        , compactCase
            "list"
            400
            ( "let f = λ(y : List Natural) → y # y in λ(x : List Natural) → "
                <> spine 40
            )
        ]

compactCase :: Text -> Int -> Text -> TestTree
compactCase name bound src =
    Tasty.HUnit.testCase (Text.unpack name) (staysCompact name bound src)

staysCompact :: Text -> Int -> Text -> IO ()
staysCompact name bound src = do
    parsed <- parseExpr src
    let out = Core.normalize parsed
        size = nodeCount out
        again = Core.normalize out
    Tasty.HUnit.assertBool
        (Text.unpack name ++ " has " ++ show size ++ " nodes")
        (size < bound && hasLet out)
    Tasty.HUnit.assertEqual
        "idempotent"
        (alphaText out)
        (alphaText again)
    -- Two large towers of this frame. Equality peels the iterator spine.
    Tasty.HUnit.assertBool
        "judgmentally equal"
        (Core.judgmentallyEqual out parsed)

multi :: Text -> Text -> Int -> Text
multi dom step n =
    "let f = " <> step <> " in λ(x : " <> dom <> ") → " <> spine n

agreeSeed :: Text -> Int -> Text -> Text -> TestTree
agreeSeed name n step seed =
    Tasty.HUnit.testCase (Text.unpack name) $ do
        stepE <- parseExpr step
        seedE <- parseExpr seed
        let src = "let f = " <> step <> " in " <> applyN n "f" ("(" <> seed <> ")")
        parsed <- parseExpr src
        let oracle = Core.nflbOracle (Core.normalizeBeta parsed)
            got = Core.nflbFastIter n stepE seedE
        Tasty.HUnit.assertEqual "fast" (alphaText oracle) (alphaText got)

applyN :: Int -> Text -> Text -> Text
applyN n f seed = go n
  where
    go 0 = seed
    go k = f <> " (" <> go (k - 1) <> ")"

stepLong :: Text
stepLong = "λ(y : Natural) → (((((y + 4) + 5) + 6) + 7) + 8) + 9"

stepShort :: Text
stepShort = "λ(y : Natural) → (((y + 4) + 5) + 6) + 7"

frame :: [Text] -> Text -> Text
frame lits hole = foldl (\acc n -> "(" <> acc <> " + " <> n <> ")") hole lits

tower :: [Text] -> Int -> Text -> Text
tower lits n hole = iterate (frame lits) hole !! n

spine :: Int -> Text
spine n = go n
  where
    go 0 = "x"
    go k = "f (" <> go (k - 1) <> ")"

-- | Oracle, direct normalize, idempotence, and β-equality, without a golden.
roundTrip :: Text -> Text -> TestTree
roundTrip name source =
    Tasty.HUnit.testCase (Text.unpack name) $ do
        parsed <- parseExpr source
        let oracle = Core.nflbOracle (Core.normalizeBeta parsed)
            direct = Core.normalize parsed
            again = Core.normalize direct
            beta = Core.normalizeBeta (Core.stripLets (Core.denote direct))
            betaSrc = Core.normalizeBeta parsed
        Tasty.HUnit.assertEqual "direct" (alphaText oracle) (alphaText direct)
        Tasty.HUnit.assertEqual "idempotent" (alphaText oracle) (alphaText again)
        Tasty.HUnit.assertEqual "beta" (alphaText betaSrc) (alphaText beta)

same :: Text -> [Text] -> Text -> TestTree
same name sources expected =
    Tasty.HUnit.testCase (Text.unpack name) $ do
        want <- alphaText <$> parseExpr expected
        mapM_ (one want) sources
  where
    one want source = do
        parsed <- parseExpr source
        let oracle = Core.nflbOracle (Core.normalizeBeta parsed)
            direct = Core.normalize parsed
            again  = Core.normalize direct
        let beta = Core.normalizeBeta (Core.stripLets (Core.denote direct))
            betaSrc = Core.normalizeBeta parsed
        Tasty.HUnit.assertEqual "oracle" want (alphaText oracle)
        Tasty.HUnit.assertEqual "direct" want (alphaText direct)
        Tasty.HUnit.assertEqual "idempotent" (alphaText oracle) (alphaText again)
        Tasty.HUnit.assertEqual "beta" (alphaText betaSrc) (alphaText beta)

agree :: Text -> Int -> Text -> TestTree
agree name n step =
    Tasty.HUnit.testCase (Text.unpack name) $ do
        stepE <- parseExpr step
        let src = "let f = " <> step <> " in λ(x : Natural) → " <> spine n
        parsed <- parseExpr src
        let oracle = alphaText (Core.nflbOracle (Core.normalizeBeta parsed))
            raw = Core.nflbFastIter n stepE (Core.Var (Core.V "x" 0))
            wrapped =
                Core.Lam
                    mempty
                    (Core.makeFunctionBinding "x" Core.Natural)
                    raw
            got = alphaText (Core.nflbFloat wrapped)
        Tasty.HUnit.assertEqual "fast" oracle got

-- The frame's inner binder and the seed's binder used to be minted from two
-- counters that both started at _b0, so the seed's free _b1 was captured.
agreeBinders :: TestTree
agreeBinders =
    Tasty.HUnit.testCase "frame and seed share one name supply" $ do
        let step = "λ(y : Natural) → λ(z : Natural) → [y, z]"
            seed = "λ(w : Natural) → [_b1]"
            src = "let f = " <> step <> " in f (f (" <> seed <> "))"
        stepE <- parseExpr step
        seedE <- parseExpr seed
        parsed <- parseExpr src
        let oracle = Core.nflbOracle (Core.normalizeBeta parsed)
            got = Core.nflbFastIter 2 stepE seedE
            beta = Core.normalizeBeta (Core.stripLets (Core.denote got))
            betaSrc = Core.normalizeBeta parsed
        Tasty.HUnit.assertEqual "fast" (alphaText oracle) (alphaText got)
        Tasty.HUnit.assertEqual "beta" (alphaText betaSrc) (alphaText beta)

parseExpr :: Text -> IO (Expr Parser.Src Core.Import)
parseExpr source = do
    (_, parsed) <- Core.throws (Parser.exprAndHeaderFromText mempty source)
    pure parsed

alphaText :: Expr s Core.Import -> Text
alphaText expr =
    let noted =
            Core.renote (Core.alphaNormalize (Core.denote expr))
                :: Expr Parser.Src Core.Import
        doc = Pretty.prettyCharacterSet Pretty.Unicode noted
        stream = Pretty.layout (doc <> "\n")
    in  Doc.Render.Text.renderStrict stream

nodeCount :: Expr s a -> Int
nodeCount e = 1 + sum (map nodeCount (Lens.toListOf Core.subExpressions e))

hasLet :: Expr s a -> Bool
hasLet (Let _ _) = True
hasLet e         = any hasLet (Lens.toListOf Core.subExpressions e)
