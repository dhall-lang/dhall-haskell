{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Canonical DAG CBOR. This is the semantic-hash and semantic-cache encoding.
--
-- Envelope: @["Dhall-DAG", 1, nodes, root]@. Each node is encoded with the
-- existing expression CBOR labels, with child edges as @Var \"_\" n@ referring
-- to @nodes[n]@. Canonical node order is depth-first postorder after a
-- sharing-on re-intern, so bytes do not depend on arena allocation order.
module Dhall.Core.DAG.CBOR
    ( encodeGraph
    , decodeGraph
    , hashGraph
    ) where

import Codec.Serialise (Serialise (decode, encode))
import Control.Monad   (unless, when)
import Control.Monad.ST (ST, runST)
import Control.Monad.Trans.Except (ExceptT (ExceptT), runExceptT)
import Dhall.Binary ()
import Data.ByteString (ByteString)
import Data.Foldable   (foldl', toList)
import Data.Functor.Identity (Identity (..))
import Data.List       (sortOn)
import Data.STRef      (modifySTRef', newSTRef, readSTRef)
import Data.Void       (Void)
import Data.Word       (Word32)
import Dhall.Core.DAG
    ( Builder
    , CoreGraph
    , CoreNode (..)
    , NodeId (..)
    , SharingMode (..)
    , childIds
    , freeze
    , intern
    , lookupNode
    , newBuilder
    , nodeToExpr
    , rootId
    , syntaxToNode
    , traverseIds
    )
import Dhall.Crypto    (SHA256Digest, sha256Hash)
import Dhall.Syntax
    ( Expr (..)
    , Var (..)
    )

import qualified Codec.CBOR.Decoding  as Decoding
import qualified Codec.CBOR.Encoding  as Encoding
import qualified Codec.CBOR.Read      as Read
import qualified Codec.CBOR.Write     as Write
import qualified Data.ByteString.Lazy as Lazy
import qualified Data.HashMap.Strict  as HashMap
import qualified Data.Sequence        as Seq
import qualified Data.Vector.Mutable  as MV

-- | SHA-256 of the canonical DAG CBOR. This is the semantic integrity hash.
hashGraph :: CoreGraph Void -> SHA256Digest
hashGraph = sha256Hash . encodeGraph

-- Hard cap so a compact malicious envelope cannot allocate unbounded nodes.
maxDagNodes :: Int
maxDagNodes = 1000000

-- | Canonical DAG CBOR: @["Dhall-DAG", 1, nodes, root]@.
encodeGraph :: (Eq a, Serialise (Expr Void a)) => CoreGraph a -> ByteString
encodeGraph g0 =
    Write.toStrictByteString encoding
  where
    (nodes, root) = canonicalize g0
    encoding =
            Encoding.encodeListLen 4
        <>  Encoding.encodeString "Dhall-DAG"
        <>  Encoding.encodeInt 1
        <>  Encoding.encodeListLen (fromIntegral (length nodes))
        <>  mconcat (map (encode . nodeToPlaceholder) nodes)
        <>  Encoding.encodeInt (fromIntegral root)

decodeGraph :: (Eq a, Serialise (Expr Void a)) => ByteString -> Either String (CoreGraph a)
decodeGraph bytes =
    case Read.deserialiseFromBytes decodeEnvelope (Lazy.fromStrict bytes) of
        Left err        -> Left (show err)
        Right ("", g)   -> return g
        Right _         -> Left "Dhall.Core.DAG.CBOR.decodeGraph: trailing data"

decodeEnvelope :: (Eq a, Serialise (Expr Void a)) => Decoding.Decoder s (CoreGraph a)
decodeEnvelope = do
    n <- Decoding.decodeListLen
    unless (n == 4) (fail "DAG CBOR envelope must have 4 elements")
    tag <- Decoding.decodeString
    unless (tag == "Dhall-DAG") (fail "expected Dhall-DAG tag")
    ver <- Decoding.decodeInt
    unless (ver == 1) (fail "unsupported DAG CBOR version")
    len <- Decoding.decodeListLen
    when (len < 1) (fail "DAG CBOR node table is empty")
    when (len > maxDagNodes) (fail "DAG CBOR node count exceeds limit")
    nodes <- mapM (\_ -> decode) [1 .. len]
    root <- Decoding.decodeInt
    case internPlaceholders nodes (fromIntegral root) of
        Left err -> fail err
        Right g  -> return g

-- Re-intern with sharing on, then number nodes by DFS postorder over
-- canonical child order. The root is last.
canonicalize :: Eq a => CoreGraph a -> ([CoreNode a], Word32)
canonicalize g0 = runST $ do
    b <- newBuilder SharingOn
    r <- internCanonical b g0 (rootId g0)
    g <- freeze b r
    let order = postorder g
        oldToNew = HashMap.fromList (zip order [0 :: Word32 ..])
        remap (NodeId i) = NodeId (oldToNew HashMap.! i)
        remapNode node = runIdentity (traverseIds (Identity . remap) node)
        nodes = [ remapNode (lookupNode g (NodeId i)) | i <- order ]
        root' = oldToNew HashMap.! unNodeId (rootId g)
    return (nodes, root')

-- | Re-intern, sorting record and union fields so source order cannot change bytes.
internCanonical
    :: Eq a => Builder s a -> CoreGraph a -> NodeId -> ST s NodeId
internCanonical b g start = do
    memo <- newSTRef (HashMap.empty :: HashMap.HashMap Word32 NodeId)
    let go (NodeId i) = do
            m <- readSTRef memo
            case HashMap.lookup i m of
                Just nid -> return nid
                Nothing -> do
                    node' <- traverseIds go (sortFields (lookupNode g (NodeId i)))
                    nid <- intern b node'
                    modifySTRef' memo (HashMap.insert i nid)
                    return nid
    go start

sortFields :: CoreNode a -> CoreNode a
sortFields = \case
    CRecord kvs -> CRecord (sortOn fst kvs)
    CRecordLit kvs -> CRecordLit (sortOn fst kvs)
    CUnion kts -> CUnion (sortOn fst kts)
    node -> node

postorder :: CoreGraph a -> [Word32]
postorder g = toList (snd (go (rootId g) (HashMap.empty, Seq.empty)))
  where
    go (NodeId i) (seen, acc) =
        case HashMap.lookup i seen of
            Just () -> (seen, acc)
            Nothing ->
                let seen1 = HashMap.insert i () seen
                    kids = childIds (lookupNode g (NodeId i))
                    (seen2, acc2) = foldl' (\st c -> go c st) (seen1, acc) kids
                in  (seen2, acc2 Seq.|> i)

internPlaceholders
    :: Eq a
    => [Expr Void a]
    -> Word32
    -> Either String (CoreGraph a)
internPlaceholders exprs root = runST $ do
    let bound = length exprs
    if fromIntegral root >= bound
        then return (Left "root index out of range")
        else do
            b <- newBuilder SharingOn
            ids <- MV.unsafeNew bound
            result <- internAll b ids 0 exprs
            case result of
                Left err -> return (Left err)
                Right () -> do
                    rootNode <- MV.unsafeRead ids (fromIntegral root)
                    Right <$> freeze b rootNode

internAll
    :: Eq a
    => Builder s a
    -> MV.MVector s NodeId
    -> Int
    -> [Expr Void a]
    -> ST s (Either String ())
internAll _ _ _ [] = return (Right ())
internAll b ids i (e:es) = do
    r <- internOne b ids i e
    case r of
        Left err -> return (Left err)
        Right nid -> do
            MV.unsafeWrite ids i nid
            internAll b ids (i + 1) es

-- | Resolve child @Var \"_\" n@ against already-interned nodes @0..i-1@.
-- The top-level node is always interned, even if it is itself a @Var@.
internOne
    :: Eq a
    => Builder s a
    -> MV.MVector s NodeId
    -> Int
    -> Expr Void a
    -> ST s (Either String NodeId)
internOne b ids i e = do
    built <- exprToNode (resolveChild ids i) e
    case built of
        Left err   -> return (Left err)
        Right node -> Right <$> intern b node

resolveChild
    :: MV.MVector s NodeId
    -> Int
    -> Expr Void a
    -> ST s (Either String NodeId)
resolveChild ids limit = \case
    Var (V "_" n)
        | n >= 0 && fromIntegral n < limit ->
            Right <$> MV.unsafeRead ids (fromIntegral n)
        | otherwise ->
            return (Left "DAG CBOR child reference is out of range or not child-before-parent")
    _ ->
        return (Left "DAG CBOR child field is not a node reference")

exprToNode
    :: Monad m
    => (Expr Void a -> m (Either String NodeId))
    -> Expr Void a
    -> m (Either String (CoreNode a))
exprToNode go0 = runExceptT . syntaxToNode (ExceptT . go0)

nodeToPlaceholder :: CoreNode a -> Expr Void a
nodeToPlaceholder = nodeToExpr ref
  where
    ref (NodeId i) = Var (V "_" (fromIntegral i))
