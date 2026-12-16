{-# LANGUAGE BangPatterns      #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Normal form with let-bindings.
--
-- 'shareFactor' is the reference expander: it runs Share and Factor on a
-- β-normal expression. Production quoting of a large iteration does not call
-- it. 'fastIter' decides a single-hole tower from one copy of the frame.
module Dhall.NFLB
    ( shareFactor
    , fastIter
    , floatClosed
    ) where

import Data.Bifunctor            (first)
import Data.Foldable             (foldl', toList)
import Data.List                 (minimumBy, partition)
import Data.Text                 (Text)
import Data.Void                 (Void)
import Dhall.Syntax              hiding (internalError)
import Prelude                   hiding (succ)

import qualified Control.Monad.State.Strict as State
import qualified Data.ByteString            as ByteString
import qualified Data.IntMap.Strict         as IntMap
import qualified Data.IntSet                as IntSet
import qualified Data.Map.Strict            as Map
import qualified Data.Set                   as Set
import qualified Data.Text                  as Text
import qualified Dhall.Map
import qualified Lens.Micro                 as Lens

-- | Reference NFLB of a β-normal expression: Share, then Factor.
--
-- The argument must already be β-normal. This rebuilds @α(NF)@'s sharing
-- from the tree, so it is the oracle for catalog-sized terms and is not the
-- production path for a large iteration.
shareFactor :: Eq a => Expr s a -> Expr t a
shareFactor e =
    let shared = shareExpr Nothing (denote e)
    in  renote (factorTop shared)

-- | NFLB of a single-hole iteration of @lam@, @n@ times, around @seed@.
--
-- @lam@ is a λ whose bound variable occurs once. Closed pieces of the frame
-- are shared with multiplicity @n@. The tower is built only when factoring
-- does not strictly shrink it.
fastIter :: Eq a => Int -> Expr s a -> Expr s a -> Expr t a
fastIter n lam0 seed0 =
    let (lamU, seedU) = uniquifyTwo (denote lam0) (denote seed0)
    in  case lamU of
            Lam cs fb body
                | n >= 2 && countOcc (functionBindingVariable fb) body == 1 ->
                    fastSingle
                        n
                        cs
                        (functionBindingVariable fb)
                        (functionBindingAnnotation fb)
                        body
                        seedU
            Lam _ fb body ->
                renote
                    (shareFactor
                        (nest (functionBindingVariable fb) body seedU n))
            _ -> renote (shareFactor (apps lamU n seedU))
  where
    fastSingle depth cs y ty body seed =
        let shared = shareUnique (Just (y, depth)) body
            (lets, frame) = peelLets shared
            frameR = normInk frame
            seedE = shareFactor seed
            seedI = normInk seedE
            stage1 = fromIntegral depth * (frameR - 1) + seedI
            fName = "_step"
            lam = Lam cs (makeFunctionBinding y ty) frame
            spine = apps (var fName) depth seedE
            factored = 1 + normInk lam + normInk spine
            nested = nest y frame seedE depth
            chosen
                | stage1 > factored = Let (makeBinding fName lam) spine
                | otherwise = nested
        in  renote (wrapLets lets chosen)

-- | Pull a @let@ out of a λ or ∀ when the right-hand side does not mention
-- that binder. Repeated until every such binding sits at its scope.
floatClosed :: Expr s a -> Expr t a
floatClosed = renote . go . denote
  where
    go (Lam cs fb b) = pullLam cs fb (go b)
    go (Pi cs x a b) = pullPi cs x (go a) (go b)
    go (Let b body)  = Let b { value = go (value b) } (go body)
    go e             = onKids go e

    pullLam cs fb body@(Let b rest)
        | not (mentions (functionBindingVariable fb) (value b)) =
            Let b (pullLam cs fb rest)
        | otherwise = Lam cs fb body
    pullLam cs fb body = Lam cs fb body

    pullPi cs x a body@(Let b rest)
        | not (mentions x (value b)) = Let b (pullPi cs x a rest)
        | otherwise = Pi cs x a body
    pullPi cs x a body = Pi cs x a body

-- Ink ----------------------------------------------------------------------

inkNat :: Integer -> Integer
inkNat n =
    let bits = ceilLog2 (1 + abs n)
    in  1 + max 1 bits

ceilLog2 :: Integer -> Integer
ceilLog2 n
    | n <= 1    = 0
    | otherwise = floorLog2 (n - 1) + 1

floorLog2 :: Integer -> Integer
floorLog2 = go 0
  where
    go !acc k
        | k <= 1    = acc
        | otherwise = go (acc + 1) (k `div` 2)

textInk :: Chunks s a -> Integer
textInk (Chunks xs t) =
    1 + fromIntegral (Text.length t + sum (map (Text.length . fst) xs))

baseCost :: Expr s a -> Integer
baseCost = \case
    BoolLit _              -> 2
    NaturalLit n           -> inkNat (fromIntegral n)
    IntegerLit n           -> inkNat n
    BytesLit b             -> 1 + fromIntegral (ByteString.length b)
    TextLit ch             -> textInk ch
    -- Constant, not 'show': every duplicated Double is kept, one copy is not.
    DoubleLit _            -> 4
    _                      -> 1

normInk :: Expr s a -> Integer
normInk e =
    let ks = kids e
        b  = baseCost e
    in  if null ks then b else b + sum (map normInk ks)

kids :: Expr s a -> [Expr s a]
kids = toList . Lens.toListOf subExpressions

onKids :: (Expr s a -> Expr s a) -> Expr s a -> Expr s a
onKids f e = replaceKids e (map f (kids e))

replaceKids :: Expr s a -> [Expr s a] -> Expr s a
replaceKids e ks =
    let (e', rest) =
            State.runState
                (Lens.traverseOf subExpressions (\_ -> State.state pop) e)
                ks
    in  case rest of
            [] -> e'
            _  -> internalError "replaceKids"
  where
    pop (k : ks') = (k, ks')
    pop []        = internalError "replaceKids: too few"

-- Names --------------------------------------------------------------------

uniquify :: Expr s a -> Expr Void a
uniquify e = State.evalState (rename (freeNames e) [] (denote e)) (0 :: Int)

-- | Rename binders in both expressions from one supply.
--
-- Fresh names skip names free in either input, so substituting one into the
-- other cannot capture.
uniquifyTwo :: Expr s a -> Expr t a -> (Expr Void a, Expr Void a)
uniquifyTwo e1 e2 =
    State.evalState
        ((,) <$> rename banned [] (denote e1) <*> rename banned [] (denote e2))
        (0 :: Int)
  where
    banned = Set.union (freeNames e1) (freeNames e2)

rename
    :: Set.Set Text
    -> [(Text, Text)]
    -> Expr Void a
    -> State.State Int (Expr Void a)
rename banned = go
  where
    go env (Lam cs fb b) = do
        dom <- go env (functionBindingAnnotation fb)
        u <- fresh
        body <- go ((functionBindingVariable fb, u) : env) b
        let fb' = fb
                { functionBindingVariable = u
                , functionBindingAnnotation = dom
                }
        pure (Lam cs fb' body)
    go env (Pi cs x a b) = do
        a' <- go env a
        u <- fresh
        b' <- go ((x, u) : env) b
        pure (Pi cs u a' b')
    go env (Let b body) = do
        ann <- traverse (traverse (go env)) (annotation b)
        val <- go env (value b)
        u <- fresh
        body' <- go ((variable b, u) : env) body
        pure (Let b { annotation = ann, value = val, variable = u } body')
    go env (Var (V x i)) =
        pure $ case resolve x i env of
            Just u  -> Var (V u 0)
            Nothing -> Var (V x i)
    go env e' = Lens.traverseOf subExpressions (go env) e'

    fresh = do
        n <- State.get
        State.put (n + 1)
        let name = "_b" <> Text.pack (show n)
        if Set.member name banned then fresh else pure name

    resolve _ _ [] = Nothing
    resolve x i ((n, u) : rest)
        | n == x    = if i == 0 then Just u else resolve x (i - 1) rest
        | otherwise = resolve x i rest

-- Share --------------------------------------------------------------------

data K
    = KVar !Int
    | KFree !Text !Int
    | KBound !Int
    -- | de Bruijn level in a λ/∀ hash key. Level 0 is the binder being
    --   keyed; it is not reused for an outer binder seen under an inner λ.
    | KLevel !Int
    | KLam !Int !Int
    | KPi !Int !Int
    | KNode !Text ![Int]
    deriving (Eq, Ord, Show)

data Kind = Kv !Int | Kf | Kb !Int | Ky !Int | Kl !Int | Kp !Int | Ko !Text

data N a = N
    { nKey  :: K
    , nKids :: [Int]
    , nFree :: IntSet.IntSet
    -- | Binder ids that occur in this node as a variable or an abstracted
    --   bound token. 'close' deletes a binder from 'nFree', so canonizing
    --   has to follow this set instead of walking every sibling.
    , nAbs  :: IntSet.IntSet
    , nPos  :: !Int
    -- | 'Nothing' on a node that exists only as a hash key. 'emit' must not
    --   print one.
    , nExpr :: Maybe (Expr Void a)
    , nKind :: Kind
    }

data S a = S
    { sNext  :: !Int
    , sBid   :: !Int
    , sPos   :: !Int
    , sMap   :: !(Map.Map K Int)
    , sNodes :: !(IntMap.IntMap (N a))
    , sClose :: !(Map.Map (Int, Int) Int)
    , sBound :: !(Map.Map Int Int)
    -- | @(binder, depth, node)@ to the canonized node.
    , sCanonMap :: !(Map.Map (Int, Int, Int) Int)
    }

type M a = State.State (S a)

emptyS :: S a
emptyS = S
    { sNext = 0
    , sBid = 1
    , sPos = 0
    , sMap = Map.empty
    , sNodes = IntMap.empty
    , sClose = Map.empty
    , sBound = Map.empty
    , sCanonMap = Map.empty
    }

shareExpr :: Maybe (Text, Int) -> Expr Void a -> Expr Void a
shareExpr scale e0 = shareUnique scale (uniquify e0)

shareUnique :: Maybe (Text, Int) -> Expr Void a -> Expr Void a
shareUnique scale u =
    let (root, st) = State.runState (intern [] u) emptyS
        mult = propagate root (sNodes st)
        mult' = case scale of
            Nothing -> mult
            Just (hole, n) ->
                IntMap.mapWithKey
                    (\i m ->
                        if maybe False (mentions hole) (nExpr (sNodes st IntMap.! i))
                            then m
                            else m * fromIntegral n)
                    mult
        (_rend, keep) = analyze root mult' (sNodes st)
        blocks = orderedBlocks keep (sNodes st)
    in  emit root blocks keep (sNodes st)

intern :: [(Text, Int)] -> Expr Void a -> M a Int
intern env = \case
    Var (V x i) -> case lookup x env of
        Just bid ->
            alloc (KVar bid) [] (IntSet.singleton bid) (Just (Var (V x 0))) (Kv bid)
        Nothing ->
            alloc (KFree x i) [] IntSet.empty (Just (Var (V x i))) Kf
    Lam cs fb body -> do
        let x = functionBindingVariable fb
        domId <- intern env (functionBindingAnnotation fb)
        bid <- freshBid
        bodyId <- intern ((x, bid) : env) body
        closed <- close bid bodyId
        canon <- canonize bid closed
        fd <- freeOf domId
        fbody <- freeOf bodyId
        let expr = Lam cs fb body
            free = IntSet.union fd (IntSet.delete bid fbody)
        alloc (KLam domId canon) [domId, bodyId] free (Just expr) (Kl bid)
    Pi cs x a b -> do
        domId <- intern env a
        bid <- freshBid
        bodyId <- intern ((x, bid) : env) b
        closed <- close bid bodyId
        canon <- canonize bid closed
        fd <- freeOf domId
        fbody <- freeOf bodyId
        let expr = Pi cs x a b
            free = IntSet.union fd (IntSet.delete bid fbody)
        alloc (KPi domId canon) [domId, bodyId] free (Just expr) (Kp bid)
    e -> do
        let ks = kids e
        ids <- mapM (intern env) ks
        frees <- mapM freeOf ids
        let tag = tagOf e
            free = IntSet.unions frees
        alloc (KNode tag ids) ids free (Just e) (Ko tag)

freshBid :: M a Int
freshBid = do
    st <- State.get
    State.put st { sBid = sBid st + 1 }
    pure (sBid st)

alloc :: K -> [Int] -> IntSet.IntSet -> Maybe (Expr Void a) -> Kind -> M a Int
alloc key ks free expr kind = do
    st <- State.get
    case Map.lookup key (sMap st) of
        Just i -> pure i
        Nothing -> do
            let i = sNext st
                node = N key ks free (absOf (sNodes st) kind ks) (sPos st) expr kind
            State.put st
                { sNext = i + 1
                , sPos = sPos st + 1
                , sMap = Map.insert key i (sMap st)
                , sNodes = IntMap.insert i node (sNodes st)
                }
            pure i

-- | Binders abstracted or free in this node. A λ's own binder is included,
--   because its body still holds that variable.
absOf :: IntMap.IntMap (N a) -> Kind -> [Int] -> IntSet.IntSet
absOf nodes kind ks = case kind of
    Kv b -> IntSet.singleton b
    Kb b -> IntSet.singleton b
    Kf   -> IntSet.empty
    Ky _ -> IntSet.empty
    _    -> IntSet.unions (map (\k -> nAbs (nodes IntMap.! k)) ks)

freeOf :: Int -> M a IntSet.IntSet
freeOf i = do
    st <- State.get
    pure (nFree (sNodes st IntMap.! i))

close :: Int -> Int -> M a Int
close bid i = do
    st <- State.get
    case Map.lookup (bid, i) (sClose st) of
        Just j -> pure j
        Nothing -> do
            let n = sNodes st IntMap.! i
            if not (IntSet.member bid (nFree n))
                then memo (bid, i) i >> pure i
                else case nKind n of
                    Kv b | b == bid -> do
                        j <- boundNode bid
                        memo (bid, i) j
                        pure j
                    Kl own -> closeBind bid i own (nKids n) KLam Kl
                    Kp own -> closeBind bid i own (nKids n) KPi Kp
                    Ko tag -> do
                        memo (bid, i) i
                        ks' <- mapM (close bid) (nKids n)
                        frees <- mapM freeOf ks'
                        let free = IntSet.delete bid (IntSet.unions frees)
                        j <- alloc (KNode tag ks') ks' free Nothing (Ko tag)
                        memo (bid, i) j
                        pure j
                    _ -> memo (bid, i) i >> pure i

closeBind
    :: Int
    -> Int
    -> Int
    -> [Int]
    -> (Int -> Int -> K)
    -> (Int -> Kind)
    -> M a Int
closeBind bid i own [dom, body] key kind = do
    memo (bid, i) i
    dom' <- close bid dom
    body' <- close bid body
    bodyC <- close own body'
    fd <- freeOf dom'
    fb <- freeOf bodyC
    let free = IntSet.delete bid (IntSet.delete own (IntSet.union fd fb))
    j <- alloc (key dom' bodyC) [dom', body'] free Nothing (kind own)
    memo (bid, i) j
    pure j
closeBind bid i _ _ _ _ = memo (bid, i) i >> pure i

boundNode :: Int -> M a Int
boundNode bid = do
    st <- State.get
    case Map.lookup bid (sBound st) of
        Just i -> pure i
        Nothing -> do
            i <- alloc (KBound bid) [] IntSet.empty (Just (Var (V "_" 0))) (Kb bid)
            st' <- State.get
            State.put st' { sBound = Map.insert bid i (sBound st') }
            pure i

-- | Hash key for a λ or ∀ body.
--
-- @bid@ becomes 'KLevel' 0 in this body. Under each inner λ or ∀ the level
-- increases, and an inner binder already stored as its own 'KLevel' is left
-- in place. @a → list → list@ therefore does not share a key with
-- @list → a → list@, while two α-equal λs do.
canonize :: Int -> Int -> M a Int
canonize bid i = canonWalk bid 0 i

canonWalk :: Int -> Int -> Int -> M a Int
canonWalk bid depth i = do
    st <- State.get
    case Map.lookup (bid, depth, i) (sCanonMap st) of
        Just j -> pure j
        Nothing -> do
            let n = sNodes st IntMap.! i
            j <-
                if not (IntSet.member bid (nAbs n))
                    then pure i
                    else case (nKind n, nKey n) of
                        (_, KVar b)
                            | b == bid -> levelNode depth
                            | otherwise -> pure i
                        (_, KBound b)
                            | b == bid -> levelNode depth
                            | otherwise -> pure i
                        (_, KLevel _) -> pure i
                        (_, KFree _ _) -> pure i
                        (Kl own, KLam d c) -> rebuildBinder depth own d c KLam Kl n
                        (Kp own, KPi d c) -> rebuildBinder depth own d c KPi Kp n
                        (_, KNode tag ks) -> rebuildNode depth tag ks n
                        _ -> pure i
            st' <- State.get
            State.put st'
                { sCanonMap = Map.insert (bid, depth, i) j (sCanonMap st') }
            pure j
  where
    -- The body of this inner binder is one level further from @bid@.
    -- Canonize that binder's own variable first so a merely-closed body
    -- (KBound) becomes the same 'KLevel' 0 an interned λ would have stored.
    rebuildBinder lvl own d c mkKey mkKind n = do
        d' <- canonWalk bid lvl d
        cOwn <- canonize own c
        c' <- canonWalk bid (lvl + 1) cOwn
        if d' == d && cOwn == c && c' == c
            then pure i
            else
                alloc
                    (mkKey d' c')
                    [d', c']
                    (IntSet.delete bid (IntSet.delete own (nFree n)))
                    Nothing
                    (mkKind own)

    rebuildNode lvl tag ks n = do
        ks' <- mapM (canonWalk bid lvl) ks
        if ks' == ks
            then pure i
            else
                alloc
                    (KNode tag ks')
                    ks'
                    (IntSet.delete bid (nFree n))
                    Nothing
                    (Ko tag)

levelNode :: Int -> M a Int
levelNode depth = alloc (KLevel depth) [] IntSet.empty Nothing (Ky depth)

memo :: (Int, Int) -> Int -> M a ()
memo k v = State.modify' (\st -> st { sClose = Map.insert k v (sClose st) })

propagate :: Int -> IntMap.IntMap (N a) -> IntMap.IntMap Integer
propagate root nodes =
    foldl' step (IntMap.singleton root 1) (reverse (IntMap.keys nodes))
  where
    step acc i =
        let m = if i == root then 1 else IntMap.findWithDefault 0 i acc
            n = nodes IntMap.! i
        in  foldl'
                (\a (c, w) ->
                    if c == root
                        then a
                        else IntMap.insertWith (+) c (m * w) a)
                acc
                (weights (nKids n))

weights :: [Int] -> [(Int, Integer)]
weights xs =
    Map.toList (Map.fromListWith (+) [ (k, 1) | k <- xs ])

analyze
    :: Int
    -> IntMap.IntMap Integer
    -> IntMap.IntMap (N a)
    -> (IntMap.IntMap Integer, IntMap.IntMap Bool)
analyze root mult nodes = foldl' step (IntMap.empty, IntMap.empty) (IntMap.keys nodes)
  where
    step (rend, keep) i =
        let n = nodes IntMap.! i
            m = IntMap.findWithDefault 0 i mult
            c = rendered n rend keep
            k = i /= root && (m - 1) * c > m + 1
        in  (IntMap.insert i c rend, IntMap.insert i k keep)

    rendered n rend keep =
        let ks = nKids n
            b  = nodeBase n
            contrib j =
                if IntMap.findWithDefault False j keep
                    then 1
                    else IntMap.findWithDefault (nodeBase (nodes IntMap.! j)) j rend
        in  if null ks then b else b + sum (map contrib ks)

    nodeBase n = maybe 1 baseCost (nExpr n)

orderedBlocks
    :: IntMap.IntMap Bool
    -> IntMap.IntMap (N a)
    -> IntMap.IntMap [Int]
orderedBlocks keep nodes =
    fmap (orderKept keep nodes) grouped
  where
    grouped = IntMap.fromListWith (flip (++))
        [ (binderScope n, [i])
        | (i, True) <- IntMap.toList keep
        , let n = nodes IntMap.! i
        ]
    binderScope n
        | IntSet.null (nFree n) = -1
        | otherwise             = IntSet.findMax (nFree n)

orderKept :: IntMap.IntMap Bool -> IntMap.IntMap (N a) -> [Int] -> [Int]
orderKept keep nodes ids = go [] ids
  where
    blockScope = case ids of
        i : _ -> binderScope (nodes IntMap.! i)
        []    -> -1

    go acc [] = reverse acc
    go acc rest =
        let ready = filter (\i -> all (emitted acc) (deps i)) rest
        in  case ready of
                [] -> internalError "cyclic share block"
                _  ->
                    let pick =
                            minimumBy
                                (\x y ->
                                    compare
                                        (nPos (nodes IntMap.! x))
                                        (nPos (nodes IntMap.! y)))
                                ready
                    in  go (pick : acc) (filter (/= pick) rest)

    emitted acc d =
        d `elem` acc || binderScope (nodes IntMap.! d) /= blockScope

    binderScope n
        | IntSet.null (nFree n) = -1 :: Int
        | otherwise             = IntSet.findMax (nFree n)

    deps i = concatMap dep (nKids (nodes IntMap.! i))

    dep k
        | IntMap.findWithDefault False k keep = [k]
        | otherwise = deps k

emit :: Int -> IntMap.IntMap [Int] -> IntMap.IntMap Bool -> IntMap.IntMap (N a) -> Expr Void a
emit root blocks keep nodes = wrapScope (-1) (emitI Nothing root)
  where
    kept i = IntMap.findWithDefault False i keep

    emitI def i
        | kept i && def /= Just i = var (letName i)
        | otherwise               = emitS i

    emitS i =
        let n = nodes IntMap.! i
        in  case nKind n of
                Kl bid -> case (nKids n, nExpr n) of
                    ([d, b], Just (Lam cs fb _)) ->
                        let body = wrapScope bid (emitI Nothing b)
                            dom  = emitI Nothing d
                            fb'  = fb
                                { functionBindingAnnotation = dom
                                }
                        in  Lam cs fb' body
                    _ -> internalError "share lam"
                Kp bid -> case (nKids n, nExpr n) of
                    ([d, b], Just (Pi cs x _ _)) ->
                        let body = wrapScope bid (emitI Nothing b)
                            dom  = emitI Nothing d
                        in  Pi cs x dom body
                    _ -> internalError "share pi"
                Ky _ -> internalError "key-only node"
                _ -> case nExpr n of
                    Just e -> replaceKids e (map (emitI Nothing) (nKids n))
                    Nothing -> internalError "key-only node"

    wrapScope bid body =
        foldr
            (\i -> Let (makeBinding (letName i) (emitI (Just i) i)))
            body
            (IntMap.findWithDefault [] bid blocks)

    letName i = "_s" <> Text.pack (show i)

-- Factor -------------------------------------------------------------------

data Scope = RootScope | InBinder !Text
    deriving (Eq, Ord)

data Pend a = Pend
    { pPos  :: !Int
    , pBind :: !(Binding Void a)
    }

-- | Full decomposition search stays on for a term of at most this many nodes.
--   A larger term is searched only at a local repeated frame. Catalog terms
--   sit under the limit, so they still take the full search.
factorSearchLimit :: Int
factorSearchLimit = 2000

factorTop :: Eq a => Expr Void a -> Expr Void a
factorTop e =
    let deep = nodeCount e <= factorSearchLimit
        (e1, pend, _) = State.evalState (factor deep [] e) (0 :: Int)
        (e2, rest) = install RootScope pend e1
    in  if null rest then e2 else internalError "let escaped its scope"

nodeCount :: Expr s a -> Int
nodeCount e = 1 + sum (map nodeCount (kids e))

-- | The immediate node is a repeated frame. Only heads that compare in
--   constant time: a variable applied to its own application, or the same
--   literal operand of a binary operator. A large term has already been
--   through Share, so a repeated body is a variable.
localIter :: Expr s a -> Bool
localIter = \case
    App (Var v) (App (Var w) _) -> v == w
    NaturalPlus (NaturalPlus _ (NaturalLit b)) (NaturalLit d) -> b == d
    NaturalPlus (NaturalLit b) (NaturalPlus (NaturalLit d) _) -> b == d
    NaturalTimes (NaturalTimes _ (NaturalLit b)) (NaturalLit d) -> b == d
    NaturalTimes (NaturalLit b) (NaturalTimes (NaturalLit d) _) -> b == d
    _ -> False

factor
    :: Eq a
    => Bool
    -> [(Text, Expr Void a)]
    -> Expr Void a
    -> State.State Int (Expr Void a, [(Scope, Pend a)], ())
factor deep env e = case e of
    Let {} -> factorLets deep env e
    Lam cs fb body -> do
        (a, pa, _) <- factor deep env (functionBindingAnnotation fb)
        let x = functionBindingVariable fb
        (b, pb, _) <- factor deep ((x, a) : env) body
        let (b', rest) = install (InBinder x) pb b
        pure (Lam cs fb { functionBindingAnnotation = a } b', pa ++ rest, ())
    Pi cs x a b -> do
        (a', pa, _) <- factor deep env a
        (b', pb, _) <- factor deep ((x, a') : env) b
        let (b'', rest) = install (InBinder x) pb b'
        pure (Pi cs x a' b'', pa ++ rest, ())
    _ -> do
        m <- if deep || localIter e then tryCommit deep env e else pure Nothing
        case m of
            Just r  -> pure r
            Nothing -> factorKids deep env e

factorLets
    :: Eq a
    => Bool
    -> [(Text, Expr Void a)]
    -> Expr Void a
    -> State.State Int (Expr Void a, [(Scope, Pend a)], ())
factorLets deep env e = do
    let (lets, core) = peelLets e
        openNs = openLets env lets
        (opens, closeds) = partition (\b -> variable b `elem` openNs) lets
        view = eliminate opens core
    if null opens
        then walk lets core
        else do
            m <- if deep || localIter view then tryCommit deep env view else pure Nothing
            case m of
                Just (spine, pend, _) -> pure (rewrap closeds spine, pend, ())
                Nothing               -> walk lets core
  where
    walk [] core = factor deep env core
    walk (b : bs) core = do
        (v, pv, _) <- factor deep env (value b)
        (rest, pr, _) <- walk bs core
        pure (Let b { value = v } rest, pv ++ pr, ())

factorKids
    :: Eq a
    => Bool
    -> [(Text, Expr Void a)]
    -> Expr Void a
    -> State.State Int (Expr Void a, [(Scope, Pend a)], ())
factorKids deep env e = do
    stepped <- mapM (factor deep env) (kids e)
    let ks = map (\(x, _, _) -> x) stepped
        ps = concatMap (\(_, p, _) -> p) stepped
    pure (replaceKids e ks, ps, ())

tryCommit
    :: Eq a
    => Bool
    -> [(Text, Expr Void a)]
    -> Expr Void a
    -> State.State Int (Maybe (Expr Void a, [(Scope, Pend a)], ()))
tryCommit deep env e
    | isSkeleton e = pure Nothing
    | otherwise = case bestDec e of
        Nothing -> pure Nothing
        Just dec -> case synth env (dSeed dec) of
            Nothing -> pure Nothing
            Just ty -> do
                y <- freshName "_y"
                f <- freshName "_f"
                pos <- nextPos
                let bodyExpr = fill holeName (var y) (dCtx dec)
                (s1, ps, _) <- factor deep env (dSeed dec)
                (b1, pb, _) <- factor deep ((y, ty) : env) bodyExpr
                let lam = Lam mempty (makeFunctionBinding y ty) b1
                    spine = apps (var f) (dN dec) s1
                    built = Let (makeBinding f lam) spine
                    sc = scopeOf env lam
                    pend = Pend pos (makeBinding f lam)
                pure $
                    if normInk built < normInk e
                        then Just (spine, (sc, pend) : ps ++ pb, ())
                        else Nothing

isSkeleton :: Expr s a -> Bool
isSkeleton = \case
    Var _         -> True
    Const _       -> True
    Lam {}        -> True
    Pi {}         -> True
    Let {}        -> True
    Bool          -> True
    BoolLit _     -> True
    Natural       -> True
    NaturalLit _  -> True
    Integer       -> True
    IntegerLit _  -> True
    Double        -> True
    DoubleLit _   -> True
    Text          -> True
    TextLit (Chunks [] _) -> True
    Bytes         -> True
    BytesLit _    -> True
    _             -> False

freshName :: Text -> State.State Int Text
freshName p = do
    n <- State.get
    State.put (n + 1)
    pure (p <> Text.pack (show n))

nextPos :: State.State Int Int
nextPos = do
    n <- State.get
    State.put (n + 1)
    pure (100000 + n)

scopeOf :: [(Text, Expr Void a)] -> Expr Void a -> Scope
scopeOf env lam =
    case [ n | (n, _) <- env, mentions n lam ] of
        n : _ -> InBinder n
        []    -> RootScope

install
    :: Scope
    -> [(Scope, Pend a)]
    -> Expr Void a
    -> (Expr Void a, [(Scope, Pend a)])
install scope pend e =
    let (here, rest) = partition ((== scope) . fst) pend
        (lead, core) = peelLets e
        leadP = zipWith (\i b -> Pend i b) [0 ..] lead
        block = reorder (leadP ++ map snd here)
    in  (wrapLets block core, rest)

reorder :: [Pend a] -> [Binding Void a]
reorder ps = map pBind (go Set.empty [])
  where
    -- Free names of each right-hand side, computed once. Ordering used to
    -- walk every right-hand side once per sibling per pass.
    frees = [ (p, freeNames (value (pBind p))) | p <- ps ]
    nameSet = Set.fromList (map (variable . pBind) ps)

    go done acc
        | length ps == Set.size done = reverse acc
        | otherwise =
            case
                [ p
                | (p, fs) <- frees
                , let self = variable (pBind p)
                , Set.notMember self done
                , Set.null
                    (Set.intersection fs (Set.difference nameSet (Set.insert self done)))
                ]
            of
                [] -> internalError "cyclic factor block"
                rs ->
                    let pick = minimumBy (\x y -> compare (pPos x) (pPos y)) rs
                    in  go
                            (Set.insert (variable (pBind pick)) done)
                            (pick : acc)

wrapLets :: [Binding s a] -> Expr s a -> Expr s a
wrapLets bs e = foldr Let e bs

rewrap :: [Binding s a] -> Expr s a -> Expr s a
rewrap = wrapLets

peelLets :: Expr s a -> ([Binding s a], Expr s a)
peelLets (Let b e) = first (b :) (peelLets e)
peelLets e         = ([], e)

openLets :: [(Text, Expr s a)] -> [Binding s a] -> [Text]
openLets env lets = Set.toList (grow Set.empty)
  where
    envSet = Set.fromList (map fst env)
    frees = [ (variable b, freeNames (value b)) | b <- lets ]
    grow known =
        let known' =
                Set.fromList
                    [ n
                    | (n, fs) <- frees
                    , overlaps fs envSet || overlaps fs known
                    ]
        in  if known' == known then known else grow known'
    overlaps a b = not (Set.null (Set.intersection a b))

-- | Names free in an expression. A binder removes its own name from the body.
freeNames :: Expr s a -> Set.Set Text
freeNames = go
  where
    go (Var (V n _)) = Set.singleton n
    go (Lam _ fb b) =
        Set.union (go (functionBindingAnnotation fb)) (bound (functionBindingVariable fb) b)
    go (Pi _ x a b) = Set.union (go a) (bound x b)
    go (Let b body) =
        Set.unions
            [ go (value b)
            , maybe Set.empty (go . snd) (annotation b)
            , bound (variable b) body
            ]
    go e = Set.unions (map go (kids e))

    bound x e = Set.delete x (go e)

eliminate :: Eq a => [Binding Void a] -> Expr Void a -> Expr Void a
eliminate [] core = core
eliminate (b : bs) core =
    let v = value b
        n = variable b
        bs' = map (\b' -> b' { value = subst n v (value b') }) bs
        core' = subst n v core
    in  eliminate bs' core'

-- Decomposition ------------------------------------------------------------

holeName :: Text
holeName = "\0h"

data Dec a = Dec
    { dCtx  :: Expr Void a
    , dN    :: !Int
    , dSeed :: Expr Void a
    , dHoles :: !Int
    , dPos  :: [Int]
    }

bestDec :: Eq a => Expr Void a -> Maybe (Dec a)
bestDec e =
    let ok = [ d | d <- allDecs e, dN d >= 2, primitive (dCtx d) ]
    in  case ok of
            [] -> Nothing
            ds -> Just (minimumBy cmp ds)
  where
    cmp a b =
        compare
            (DownN (dN a), dHoles a, dPos a)
            (DownN (dN b), dHoles b, dPos b)

newtype DownN = DownN Int
    deriving Eq

instance Ord DownN where
    compare (DownN a) (DownN b) = compare b a

-- | Every way of replacing one subterm by a hole, as a decomposition of the
--   whole term. Hash-consed so equal subtrees share an id, and a candidate
--   rewrites only the path up to the root.
data Box a = Box
    { bTag  :: !Text
    , bKids :: ![Int]
    , bExpr :: !(Expr Void a)
    }

data Ix a = Ix
    { ixRoot :: !Int
    , ixBox  :: !(IntMap.IntMap (Box a))
    , ixPar  :: !(IntMap.IntMap [(Int, Int)])
    , ixOcc  :: !(IntMap.IntMap Integer)
    }

data Pat = PHole | PSame !Int | PNew !Int [Pat]

data IS a = IS
    { isNext :: !Int
    , isMap  :: !(Map.Map (Text, [Int]) Int)
    , isBox  :: !(IntMap.IntMap (Box a))
    , isPar  :: !(IntMap.IntMap [(Int, Int)])
    }

allDecs :: Eq a => Expr Void a -> [Dec a]
allDecs e =
    let ix = indexExpr e
    in  [ d | i <- IntMap.keys (ixBox ix), Just d <- [peelIx ix i] ]

indexExpr :: Expr Void a -> Ix a
indexExpr e =
    let (root, st) = State.runState (indexNode e) (IS 0 Map.empty IntMap.empty IntMap.empty)
    in  Ix root (isBox st) (isPar st) (treeOcc root (isBox st))

indexNode :: Expr Void a -> State.State (IS a) Int
indexNode e = do
    ks <- mapM indexNode (kids e)
    (i, fresh) <- internNode (tagOf e) ks e
    if fresh
        then State.modify' $ \st ->
            let add p (slot, c) = IntMap.insertWith (++) c [(i, slot)] p
            in  st { isPar = foldl' add (isPar st) (zip [0 :: Int ..] ks) }
        else pure ()
    pure i

internNode :: Text -> [Int] -> Expr Void a -> State.State (IS a) (Int, Bool)
internNode tag ks e = do
    st <- State.get
    let key = (tag, ks)
    case Map.lookup key (isMap st) of
        Just i -> pure (i, False)
        Nothing -> do
            let i = isNext st
            State.put st
                { isNext = i + 1
                , isMap = Map.insert key i (isMap st)
                , isBox = IntMap.insert i (Box tag ks e) (isBox st)
                }
            pure (i, True)

treeOcc :: Int -> IntMap.IntMap (Box a) -> IntMap.IntMap Integer
treeOcc root boxes =
    foldl' step (IntMap.singleton root 1) [root, root - 1 .. 0]
  where
    step acc i =
        let m = IntMap.findWithDefault 0 i acc
            ks = maybe [] bKids (IntMap.lookup i boxes)
        in  if m == 0
                then acc
                else foldl' (\a c -> IntMap.insertWith (+) c m a) acc ks

peelIx :: Eq a => Ix a -> Int -> Maybe (Dec a)
peelIx ix seed
    | seed == ixRoot ix = Nothing
    | IntMap.findWithDefault 0 seed (ixOcc ix) < 1 = Nothing
    | otherwise =
        let pat = buildPat ix seed
            holes = countHoles pat
        in  if holes < 1 || isHole pat
                then Nothing
                else
                    let (n, inner) = repeatPat ix pat
                        ctx = patToExpr ix pat
                        box = ixBox ix IntMap.! inner
                    in  Just (Dec ctx n (bExpr box) holes (holePos ctx))

buildPat :: Ix a -> Int -> Pat
buildPat ix needle =
    let anc = ancestors (ixPar ix) needle
        go i
            | i == needle = PHole
            | not (IntSet.member i anc) = PSame i
            | otherwise =
                let ks = bKids (ixBox ix IntMap.! i)
                in  PNew i (map go ks)
    in  go (ixRoot ix)

ancestors :: IntMap.IntMap [(Int, Int)] -> Int -> IntSet.IntSet
ancestors par needle = go IntSet.empty [needle]
  where
    go seen [] = seen
    go seen (x : xs)
        | IntSet.member x seen = go seen xs
        | otherwise =
            let ps = map fst (IntMap.findWithDefault [] x par)
            in  go (IntSet.insert x seen) (ps ++ xs)

repeatPat :: Ix a -> Pat -> (Int, Int)
repeatPat ix pat = go (ixRoot ix) 0
  where
    go cur n = case matchPat ix pat cur of
        Just inner | inner /= cur && n < 10000 -> go inner (n + 1)
        _ -> (n, cur)

matchPat :: Ix a -> Pat -> Int -> Maybe Int
matchPat ix pat hay =
    case collect pat hay of
        Just fills -> sameFill fills
        Nothing    -> Nothing
  where
    collect PHole h = Just [h]
    collect (PSame i) h
        | i == h = Just []
        | otherwise = Nothing
    collect (PNew i ps) h =
        let b = ixBox ix IntMap.! i
            o = ixBox ix IntMap.! h
        in  if bTag b == bTag o && length ps == length (bKids o)
                then concat <$> mapM (uncurry collect) (zip ps (bKids o))
                else Nothing

    sameFill [] = Nothing
    sameFill (s : ss)
        | all (== s) ss = Just s
        | otherwise = Nothing

countHoles :: Pat -> Int
countHoles = \case
    PHole -> 1
    PSame _ -> 0
    PNew _ ps -> sum (map countHoles ps)

isHole :: Pat -> Bool
isHole PHole = True
isHole _ = False

patToExpr :: Ix a -> Pat -> Expr Void a
patToExpr ix = \case
    PHole -> var holeName
    PSame i -> bExpr (ixBox ix IntMap.! i)
    PNew i ps -> replaceKids (bExpr (ixBox ix IntMap.! i)) (map (patToExpr ix) ps)

holePos :: (Eq s, Eq a) => Expr s a -> [Int]
holePos e = snd (go 0 e)
  where
    go i x
        | x == var holeName = (i + 1, [i])
        | otherwise =
            let (i', ps) = mapAccum kidsGo (i + 1) (kids x)
            in  (i', concat ps)
    kidsGo i x = go i x
    mapAccum _ i [] = (i, [])
    mapAccum f i (x : xs) =
        let (i', p) = f i x
            (i'', ps) = mapAccum f i' xs
        in  (i'', p : ps)

fill :: (Eq s, Eq a) => Text -> Expr s a -> Expr s a -> Expr s a
fill h e x
    | x == var h = e
    | otherwise  = onKids (fill h e) x

primitive :: Eq a => Expr Void a -> Bool
primitive ctx =
    let cz = fill holeName (var "\0z") ctx
    in  not (any (\d -> dN d >= 2) (allDecs cz))

synth :: [(Text, Expr s a)] -> Expr s a -> Maybe (Expr s a)
synth env = \case
    Var (V n i) -> lookupVar n i env
    NaturalLit _ -> Just Natural
    NaturalPlus _ _ -> Just Natural
    NaturalTimes _ _ -> Just Natural
    IntegerLit _ -> Just Integer
    BoolLit _ -> Just Bool
    TextLit _ -> Just Text
    BytesLit _ -> Just Bytes
    ListLit (Just t) _ -> Just (App List t)
    ListLit Nothing xs -> case toList xs of
        s : _ -> do
            t <- synth env s
            pure (App List t)
        [] -> Nothing
    Some a -> do
        t <- synth env a
        pure (App Optional t)
    App f _ -> case synth env f of
        Just (Pi _ _ _ b) -> Just b
        _                 -> Nothing
    _ -> Nothing

lookupVar :: Text -> Int -> [(Text, Expr s a)] -> Maybe (Expr s a)
lookupVar _ _ [] = Nothing
lookupVar n i ((x, t) : rest)
    | n == x    = if i == 0 then Just t else lookupVar n (i - 1) rest
    | otherwise = lookupVar n i rest

-- fastIter helpers ---------------------------------------------------------

nest :: Text -> Expr s a -> Expr s a -> Int -> Expr s a
nest _ _ seed 0 = seed
nest y frame seed n = subst y (nest y frame seed (n - 1)) frame

apps :: Expr s a -> Int -> Expr s a -> Expr s a
apps _ 0 s = s
apps f n s = apps f (n - 1) (App f s)

var :: Text -> Expr s a
var n = Var (V n 0)

subst :: Text -> Expr s a -> Expr s a -> Expr s a
subst name val = go
  where
    go (Var (V n i)) | n == name && i == 0 = val
    go (Lam cs fb b)
        | functionBindingVariable fb == name =
            Lam cs fb { functionBindingAnnotation = go (functionBindingAnnotation fb) } b
        | otherwise =
            Lam cs fb { functionBindingAnnotation = go (functionBindingAnnotation fb) } (go b)
    go (Pi cs x a b)
        | x == name = Pi cs x (go a) b
        | otherwise = Pi cs x (go a) (go b)
    go (Let b body)
        | variable b == name =
            Let b { annotation = fmap (fmap go) (annotation b), value = go (value b) } body
        | otherwise =
            Let b { annotation = fmap (fmap go) (annotation b), value = go (value b) } (go body)
    go e = onKids go e

countOcc :: Text -> Expr s a -> Int
countOcc name = go
  where
    go (Var (V n _)) = if n == name then 1 else 0
    go (Lam _ fb b) =
        go (functionBindingAnnotation fb)
            + if functionBindingVariable fb == name then 0 else go b
    go (Pi _ x a b) =
        go a + if x == name then 0 else go b
    go (Let b body) =
        go (value b)
            + maybe 0 (go . snd) (annotation b)
            + if variable b == name then 0 else go body
    go e = sum (map go (kids e))

mentions :: Text -> Expr s a -> Bool
mentions name = go
  where
    go (Var (V n _)) = n == name
    go (Lam _ fb b) =
        go (functionBindingAnnotation fb)
            || (functionBindingVariable fb /= name && go b)
    go (Pi _ x a b) = go a || (x /= name && go b)
    go (Let b body) =
        go (value b)
            || maybe False (go . snd) (annotation b)
            || (variable b /= name && go body)
    go e = any go (kids e)

-- Tags ---------------------------------------------------------------------

tagOf :: Expr s a -> Text
tagOf = \case
    Const k -> "Const:" <> Text.pack (show k)
    Var (V x i) -> "V:" <> x <> "@" <> Text.pack (show i)
    Lam _ fb _ -> "Lam:" <> functionBindingVariable fb
    Pi _ x _ _ -> "Pi:" <> x
    App _ _ -> "App"
    Let b _ -> "Let:" <> variable b
    Annot _ _ -> "Annot"
    Bool -> "Bool"
    BoolLit b -> "BoolLit:" <> Text.pack (show b)
    BoolAnd _ _ -> "BoolAnd"
    BoolOr _ _ -> "BoolOr"
    BoolEQ _ _ -> "BoolEQ"
    BoolNE _ _ -> "BoolNE"
    BoolIf _ _ _ -> "BoolIf"
    Bytes -> "Bytes"
    BytesLit b -> "BytesLit:" <> Text.pack (show (ByteString.unpack b))
    Natural -> "Natural"
    NaturalLit n -> "NaturalLit:" <> Text.pack (show n)
    NaturalFold -> "NaturalFold"
    NaturalBuild -> "NaturalBuild"
    NaturalIsZero -> "NaturalIsZero"
    NaturalEven -> "NaturalEven"
    NaturalOdd -> "NaturalOdd"
    NaturalToInteger -> "NaturalToInteger"
    NaturalShow -> "NaturalShow"
    NaturalSubtract -> "NaturalSubtract"
    NaturalPlus _ _ -> "NaturalPlus"
    NaturalTimes _ _ -> "NaturalTimes"
    Integer -> "Integer"
    IntegerLit n -> "IntegerLit:" <> Text.pack (show n)
    IntegerClamp -> "IntegerClamp"
    IntegerNegate -> "IntegerNegate"
    IntegerShow -> "IntegerShow"
    IntegerToDouble -> "IntegerToDouble"
    Double -> "Double"
    DoubleLit d -> "DoubleLit:" <> Text.pack (show d)
    DoubleShow -> "DoubleShow"
    Text -> "Text"
    TextLit (Chunks segs lit) ->
        "TextLit:" <> Text.pack (show (map fst segs, lit))
    TextAppend _ _ -> "TextAppend"
    TextReplace -> "TextReplace"
    TextShow -> "TextShow"
    Date -> "Date"
    DateLiteral d -> "DateLiteral:" <> Text.pack (show d)
    DateShow -> "DateShow"
    Time -> "Time"
    TimeLiteral h m s frac prec ->
        "TimeLiteral:" <> Text.pack (show (h, m, s, frac, prec))
    TimeShow -> "TimeShow"
    TimeZone -> "TimeZone"
    TimeZoneLiteral z -> "TZ:" <> Text.pack (show z)
    TimeZoneShow -> "TimeZoneShow"
    List -> "List"
    ListLit t _ -> "ListLit:" <> maybe "none" (const "some") t
    ListAppend _ _ -> "ListAppend"
    ListBuild -> "ListBuild"
    ListFold -> "ListFold"
    ListLength -> "ListLength"
    ListHead -> "ListHead"
    ListLast -> "ListLast"
    ListIndexed -> "ListIndexed"
    ListReverse -> "ListReverse"
    Optional -> "Optional"
    Some _ -> "Some"
    None -> "None"
    Record m -> "Record:" <> Text.intercalate "," (Dhall.Map.keys m)
    RecordLit m -> "RecordLit:" <> Text.intercalate "," (Dhall.Map.keys m)
    Union m ->
        "Union:" <> Text.intercalate ","
            [ k <> maybe "!" (const ":") v | (k, v) <- Dhall.Map.toList m ]
    Combine _ mt _ _ -> "Combine:" <> maybe "" id mt
    CombineTypes _ _ _ -> "CombineTypes"
    Prefer _ ann _ _ ->
        "Prefer:" <> case ann of
            PreferFromSource     -> "src"
            PreferFromCompletion -> "cmp"
    RecordCompletion _ _ -> "RecordCompletion"
    Merge _ _ mt -> "Merge:" <> maybe "none" (const "some") mt
    ToMap _ mt -> "ToMap:" <> maybe "none" (const "some") mt
    ShowConstructor _ -> "ShowConstructor"
    Field _ fs -> "Field:" <> fieldSelectionLabel fs
    Project _ (Left xs) -> "ProjectL:" <> Text.intercalate "," xs
    Project _ (Right _) -> "ProjectR"
    Assert _ -> "Assert"
    Equivalent _ _ _ -> "Equivalent"
    With _ p _ ->
        "With:" <> Text.intercalate ","
            [ case c of
                WithLabel t -> t
                WithQuestion -> "?"
            | c <- toList p
            ]
    Note _ e -> tagOf e
    ImportAlt _ _ -> "ImportAlt"
    Embed _ -> "Embed"

internalError :: String -> a
internalError msg = error ("Dhall.NFLB: " <> msg)
