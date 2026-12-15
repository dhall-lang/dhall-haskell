{-# LANGUAGE OverloadedStrings #-}

-- | Time common-subexpression elimination on one large scope.
--
-- The expression is a lambda whose body is a list of 1000 distinct
-- five-field records, each written twice.  Building that term is not
-- timed.  "hoist" is the normal pass.  "no hoist" is the same traversal
-- with the size gate set so high that nothing is extracted.
module Main (main) where

import Data.Void        (Void)
import Test.Tasty.Bench

import qualified Data.Sequence as Seq
import qualified Dhall.Core    as Core
import qualified Dhall.Map     as Map
import qualified Dhall.Pretty  as Pretty

pairCount :: Int
pairCount = 1000

duplicatePairs :: Core.Expr Void Void
duplicatePairs =
    Core.Lam Pretty.AutoInferCharSet (Core.makeFunctionBinding "x" Core.Natural) body
  where
    body =
        Core.ListLit Nothing (Seq.fromList (concatMap pair [1 .. pairCount]))

    pair i =
        let record = recordOf (fromIntegral i)
        in [record, record]

    recordOf n =
        Core.RecordLit $
            Map.fromList
                [ ("a", field n)
                , ("b", field n)
                , ("c", field n)
                , ("d", field n)
                , ("e", field n)
                ]

    field n = Core.makeRecordField (Core.NaturalLit n)

noHoist :: Core.CSEOptions
noHoist = Core.defaultCSEOptions { Core.cseMinNodes = maxBound }

main :: IO ()
main =
    defaultMain
        [ env (pure duplicatePairs) $ \expr ->
            bgroup "1000 duplicate pairs in one lambda"
                [ bench "hoist" $ nf (Core.cse Core.defaultCSEOptions) expr
                , bench "no hoist" $ nf (Core.cse noHoist) expr
                ]
        ]
