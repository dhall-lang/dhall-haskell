{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Exception (throw)
import Data.Text         (Text)
import Data.Void         (Void)
import Test.Tasty.Bench

import qualified Data.ByteString.Lazy
import qualified Data.Text            as Text
import qualified Data.Text.IO
import qualified Dhall.Binary
import qualified Dhall.Core           as Dhall
import qualified Dhall.Parser         as Dhall

type ParseFunction =
    String -> Text -> Either Dhall.ParseError (Dhall.Header, Dhall.Expr Dhall.Src Dhall.Import)

-- | Parser implementations to compare.
--
-- `exprAndHeaderFromText` is the Happy parser on any input these benchmarks
-- accept, so timing it separately would repeat the "happy" group.  Megaparsec
-- runs only after Happy rejects the input.
implementations :: [(String, ParseFunction)]
implementations =
    [ ("megaparsec" , Dhall.megaparsecExprAndHeaderFromText)
    , ("happy"      , Dhall.happyExprAndHeaderFromText)
    ]

parseWith :: ParseFunction -> Text -> Either Dhall.ParseError (Dhall.Expr Dhall.Src Dhall.Import)
parseWith parse text = fmap snd (parse "(input)" text)

-- Note: do not use !expr below, to avoid the bug mentioned here https://github.com/UnkindPartition/tasty/issues/401
benchExprFromText :: ParseFunction -> String -> Text -> Benchmark
benchExprFromText parse name expr =
    bench name $ whnf (parseWith parse) expr

benchExprFromBytes :: String -> Data.ByteString.Lazy.ByteString -> Benchmark
benchExprFromBytes name bs = bench name (nf f bs)
  where
    f bytes =
        case Dhall.Binary.decodeExpression bytes of
            Left  exception  -> error (show exception)
            Right expression -> expression :: Dhall.Expr Void Dhall.Import

-- Note: do not use !expr below, to avoid the bug mentioned here https://github.com/UnkindPartition/tasty/issues/401
benchNfExprFromText :: ParseFunction -> String -> Text -> Benchmark
benchNfExprFromText parse name expr =
    bench name $ nf (either throw id . parseWith parse) expr

-- Parse a natural literal and `nf` the `Natural` itself, not the surrounding `Expr`.
benchParsedNatural :: ParseFunction -> String -> Text -> Benchmark
benchParsedNatural parse name expr =
    bench name $ nf parsedNatural expr
  where
    parsedNatural text =
        case parseWith parse text of
            Left err -> throw err
            Right e  -> go e

    go (Dhall.Note _ e)      = go e
    go (Dhall.NaturalLit n)  = n
    go other                 =
        error ("expected a natural literal, got: " <> take 80 (show other))

textBenchmarks :: ParseFunction -> [Benchmark]
textBenchmarks parse =
    [ env issue108Text $ \it ->
        benchExprFromText parse "Issue #108" it
    , benchExprFromText parse "Deeply nested parentheses" (Text.replicate 1000 "(" <> "x" <> Text.replicate 1000 ")")
    , benchExprFromText parse "Deeply nested brackets" (Text.replicate 1000 "[" <> " 0 " <> Text.replicate 1000 "]")
    , benchExprFromText parse "Long variable names" (Text.replicate 1000000 "x")
    , benchExprFromText parse "Large number of function arguments" (Text.replicate 10000 "x ")
    , benchExprFromText parse "Long double-quoted strings (10M chars)" ("\"" <> Text.replicate 10000000 "x" <> "\"")
    , benchExprFromText parse "Long single-quoted strings (10M chars)" ("''\n" <> Text.replicate 10000000 "x" <> "\n''")
    , benchExprFromText parse "Large natural number literal (10M digits)" (Text.replicate 10000000 "1")
    , benchExprFromText parse "Large hex number literal (10M digits)" ("0x" <> Text.replicate 10000000 "1")
    , benchExprFromText parse "Large binary number literal (10M digits)" ("0b" <> Text.replicate 10000000 "1")
    , benchParsedNatural parse "Large natural number literal (10M digits, forced)" (Text.replicate 10000000 "1")
    , benchParsedNatural parse "Large hex number literal (10M digits, forced)" ("0x" <> Text.replicate 10000000 "1")
    , benchParsedNatural parse "Large binary number literal (10M digits, forced)" ("0b" <> Text.replicate 10000000 "1")
    , benchExprFromText parse "Whitespace" (Text.replicate 1000000 " " <> "x")
    , benchExprFromText parse "Line comment" ("x -- " <> Text.replicate 1000000 " ")
    , benchExprFromText parse "Block comment" ("x {- " <> Text.replicate 1000000 " " <> "-}")
    , env cpkgExample $ \cpkg ->
        bgroup "CPkg"
            [ benchExprFromText parse "parse" cpkg
            , benchNfExprFromText parse "Text" cpkg
            ]
    ]

main :: IO ()
main =
    defaultMain
        (   [ env issue108Bytes $ \ib ->
                benchExprFromBytes "Issue #108/Binary" ib
            , env kubernetesExample $
                benchExprFromBytes "Kubernetes/Binary"
            , env cpkgExample $ \cpkg ->
                bench "CPkg lex" $ whnf lexPhase cpkg
            ]
        <>  [ bgroup name (textBenchmarks parse) | (name, parse) <- implementations ]
        )
    where
        lexPhase text =
            case Dhall.lexTokenCount "(input)" text of
                Nothing -> error "lex failed"
                Just n  -> n

cpkgExample :: IO Text
cpkgExample = Data.Text.IO.readFile "benchmark/parser/examples/cpkg.dhall"

issue108Text :: IO Text
issue108Text = Data.Text.IO.readFile "benchmark/parser/examples/issue108.dhall"

issue108Bytes :: IO Data.ByteString.Lazy.ByteString
issue108Bytes = Data.ByteString.Lazy.readFile "benchmark/parser/examples/issue108.dhallb"

kubernetesExample :: IO Data.ByteString.Lazy.ByteString
kubernetesExample = Data.ByteString.Lazy.readFile "benchmark/parser/examples/kubernetes.dhallb"
