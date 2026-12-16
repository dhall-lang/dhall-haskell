{-# LANGUAGE AllowAmbiguousTypes  #-}
{-# LANGUAGE BangPatterns         #-}
{-# LANGUAGE FlexibleContexts     #-}
{-# LANGUAGE LambdaCase           #-}
{-# LANGUAGE OverloadedStrings    #-}
{-# LANGUAGE PatternSynonyms      #-}
{-# LANGUAGE RankNTypes           #-}
{-# LANGUAGE ScopedTypeVariables  #-}
{-# LANGUAGE StandaloneDeriving   #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns         #-}

{-| Eval-apply environment machine with conversion checking and quoting to
    normal forms. Fairly similar to GHCI's STG machine algorithmically, but much
    simpler, with no known call optimization or environment trimming.

    'vApp' forces a 'VLam' argument at the call site when 'whnfCheapType'
    (primitives, function types, and one field-level of those; not lists,
    not nested records). That bang must sit on 'vApp'
    itself: putting it in lazy 'Extend' only wraps a thunk and still leaves
    ChurchEval as @s (s (s z))@ towers. 'Natural/fold' bangs each step with
    'forceAccWHNF' (list spines; record fields that are not lists); the
    @succ acc ≡ acc@ shortcut is only for 'boundedType'. 'forceAccWHNF' is
    'NOINLINE' so that record-field walker does not inflate 'eval' (large5).
    Church-encoded *list* constructors stay lazy: see 'vApp'.

    Potential optimizations without changing Expr:

    * In conversion checking, get non-shadowing variables not by linear
      Env-walking, but by keeping track of Env size, and generating names which
      are known to be illegal as source-level names (to rule out shadowing).

    * Use HashMap Text chunks for large let-definitions blocks. "Large" vs
      "Small" is fairly cheap to determine at evaluation time.

    Potential optimizations with changing Expr:

    * Use actual full de Bruijn indices in Var instead of Text counting indices.
      Then, we'd switch to full de Bruijn levels in Val as well, and use proper
      constant time non-shadowing name generation.
-}

module Dhall.Eval (
    judgmentallyEqual
  , normalize
  , normalizeBeta
  , normalizeNFLB
  , quoteNFLB
  , nflbOracle
  , nflbFastIter
  , nflbFloat
  , alphaNormalize
  , eval
  , quote
  , quoteBounded
  , quoteCapped
  , envNames
  , countNames
  , conv
  , toVHPi
  , Closure(..)
  , Names(..)
  , Environment(..)
  , Val(..)
  , (~>)
  , textShow
  , dateShow
  , timeShow
  , timezoneShow
  ) where

import Data.Bifunctor     (first)
import Data.ByteString    (ByteString)
import Data.Foldable      (foldr', toList)
import Data.IORef         (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Sequence      (Seq, ViewL (..), ViewR (..))
import Data.Text          (Text)
import Data.Time          (Day, TimeZone)
import Data.Void          (Void)
import Data.Word          (Word8)
import Dhall.Map          (Map)
import Dhall.Set          (Set)
import GHC.Natural        (Natural)
import Lens.Micro         (anyOf, toListOf)
import Prelude            hiding (succ)
import System.IO.Unsafe   (unsafePerformIO)
import System.Mem.StableName (makeStableName)

import Dhall.Syntax
    ( Binding (..)
    , Chunks (..)
    , Const (..)
    , DhallDouble (..)
    , Expr (..)
    , FunctionBinding (..)
    , PreferAnnotation (..)
    , RecordField (..)
    , Var (..)
    , WithComponent (..)
    )

import qualified Data.Char
import qualified Data.Sequence as Sequence
import qualified Data.Set
import qualified Data.Text     as Text
import qualified Data.Time     as Time
import qualified Dhall.Map     as Map
import qualified Dhall.Set
import qualified Dhall.NFLB    as NFLB
import qualified Dhall.Syntax  as Syntax
import qualified Control.Monad.Trans.State.Strict as State
import qualified Text.Printf   as Printf

-- | Evaluation environment. The 'Val' in 'Extend' is intentionally lazy:
-- unused @let@-bound values (and unused lambda arguments, once instantiated)
-- are not forced. The environment spine is strict. 'Imports' sits at the
-- bottom and resolves an 'Embed' to one shared thunk; looking a reference up
-- does not force the other imports.
data Environment a
    = Empty
    | Imports !(a -> Val a)
    | Skip   !(Environment a) {-# UNPACK #-} !Text
    | Extend !(Environment a) {-# UNPACK #-} !Text (Val a)

instance (Show a, Show (Val a -> Val a)) => Show (Environment a) where
    showsPrec _ Empty = showString "Empty"
    showsPrec d (Imports _) =
        showParen (d > 10) (showString "Imports _")
    showsPrec d (Skip env x) =
        showParen (d > 10)
            (showString "Skip " . showsPrec 11 env . showChar ' ' . showsPrec 11 x)
    showsPrec d (Extend env x v) =
        showParen (d > 10)
            ( showString "Extend "
                . showsPrec 11 env
                . showChar ' '
                . showsPrec 11 x
                . showChar ' '
                . showsPrec 11 v
            )

errorMsg :: String
errorMsg = unlines
  [ _ERROR <> ": Compiler bug                                                        "
  , "                                                                                "
  , "An ill-typed expression was encountered during normalization.                   "
  , "Explanation: This error message means that there is a bug in the Dhall compiler."
  , "You didn't do anything wrong, but if you would like to see this problem fixed   "
  , "then you should report the bug at:                                              "
  , "                                                                                "
  , "https://github.com/dhall-lang/dhall-haskell/issues                              "
  ]
  where
    _ERROR :: String
    _ERROR = "\ESC[1;31mError\ESC[0m"


data Closure a = Closure !Text !(Environment a) !(Expr Void a) !(IORef (Maybe (Class a)))

instance (Show a, Show (Val a -> Val a)) => Show (Closure a) where
    showsPrec d (Closure x env t _) =
        showParen (d > 10) $
            showString "Closure "
                . showsPrec 11 x
                . showChar ' '
                . showsPrec 11 env
                . showChar ' '
                . showsPrec 11 t

-- | How a λ body uses its argument. 'ClCtx' is an inert context: applying it
-- to a neutral value is an iteration, not a builtin redex.
data Class a
    = ClConst (Val a)
    | ClId
    | ClCtx
    | ClOther
    | ClBusy

-- The @IORef@ has to be allocated inside the @IO@ action that also
-- mentions @x@, @env@, and @t@. A bare @unsafePerformIO (newIORef Nothing)@
-- is a CAF, so every closure would share one classification.
mkClosure :: Text -> Environment a -> Expr Void a -> Closure a
mkClosure x env t = unsafePerformIO $ do
    ref <- newIORef Nothing
    pure (Closure x env t ref)
{-# NOINLINE mkClosure #-}

data VChunks a = VChunks ![(Text, Val a)] !Text

deriving instance (Show a, Show (Val a -> Val a)) => Show (VChunks a)

instance Semigroup (VChunks a) where
  VChunks xys z <> VChunks [] z' = VChunks xys (z <> z')
  VChunks xys z <> VChunks ((x', y'):xys') z' = VChunks (xys ++ (z <> x', y'):xys') z'

instance Monoid (VChunks a) where
  mempty = VChunks [] mempty

{-| Some information is lost when `eval` converts a `Lam` or a built-in function
    from the `Expr` type to a `VHLam` of the `Val` type and `quote` needs that
    information in order to reconstruct an equivalent `Expr`.  This `HLamInfo`
    type holds that extra information necessary to perform that reconstruction
-}
data HLamInfo a
  = Prim
  -- ^ Don't store any information
  | Typed !Text (Val a)
  -- ^ Store the original name and type of the variable bound by the `Lam`
  | NaturalSubtractZero
  -- ^ The original function was a @Natural/subtract 0@.  We need to preserve
  --   this information in case the @Natural/subtract@ ends up not being fully
  --   saturated, in which case we need to recover the unsaturated built-in
  | TextReplaceEmpty
  -- ^ The original function was a @Text/replace ""@
  | TextReplaceEmptyArgument (Val a)
  -- ^ The original function was a @Text/replace "" replacement@

deriving instance (Show a, Show (Val a -> Val a)) => Show (HLamInfo a)

pattern VPrim :: (Val a -> Val a) -> Val a
pattern VPrim f = VHLam Prim f

-- | View a function type as a Haskell function on values. Dependent 'VPi'
-- closures go through 'instantiate', which is lazy in the argument: the
-- argument is forced only if the type body mentions it. Non-dependent types
-- are 'VHPi' and ignore the argument entirely (see 'boundVarOccurs').
toVHPi :: Eq a => Val a -> Maybe (Text, Val a, Val a -> Val a)
toVHPi (VPi a b@(Closure x _ _ _)) = Just (x, a, instantiate b)
toVHPi (VHPi x a b             ) = Just (x, a, b)
toVHPi  _                        = Nothing
{-# INLINABLE toVHPi #-}

-- | Whether @V x i@ occurs free in an expression (avoids importing
-- `Dhall.Normalize.freeIn`, which would create an import cycle).
--
-- Used when evaluating @Pi@ to choose @VHPi@ for non-dependent function types
-- so type-checking need not evaluate unused arguments.
boundVarOccurs :: Eq a => Text -> Int -> Expr Void a -> Bool
boundVarOccurs x i = go i
  where
    go !j = \case
        Var (V x' j') ->
            x == x' && j == j'
        Lam _ FunctionBinding{ functionBindingVariable = y
                             , functionBindingAnnotation = a } b ->
            go j a || go (if x == y then j + 1 else j) b
        Pi _ y a b ->
            go j a || go (if x == y then j + 1 else j) b
        Let (Binding _ y _ mA _ a) b ->
               maybe False (\(_, t) -> go j t) mA
            || go j a
            || go (if x == y then j + 1 else j) b
        Note _ e ->
            go j e
        expression ->
            anyOf Syntax.subExpressions (go j) expression
    
data Val a
    = VConst !Const
    | VVar !Text !Int
    | VPrimVar
    | VApp !(Val a) !(Val a)

    | VLam (Val a) {-# UNPACK #-} !(Closure a)
    | VHLam !(HLamInfo a) !(Val a -> Val a)

    | VPi (Val a) {-# UNPACK #-} !(Closure a)
    | VHPi !Text (Val a) !(Val a -> Val a)

    | VBool
    | VBoolLit !Bool
    | VBoolAnd !(Val a) !(Val a)
    | VBoolOr !(Val a) !(Val a)
    | VBoolEQ !(Val a) !(Val a)
    | VBoolNE !(Val a) !(Val a)
    | VBoolIf !(Val a) !(Val a) !(Val a)

    | VBytes
    | VBytesLit ByteString

    | VNatural
    | VNaturalLit !Natural
    | VNaturalFold !(Val a) !(Val a) !(Val a) !(Val a)
    | VNaturalBuild !(Val a)
    | VNaturalIsZero !(Val a)
    | VNaturalEven !(Val a)
    | VNaturalOdd !(Val a)
    | VNaturalToInteger !(Val a)
    | VNaturalShow !(Val a)
    | VNaturalSubtract !(Val a) !(Val a)
    | VNaturalPlus !(Val a) !(Val a)
    | VNaturalTimes !(Val a) !(Val a)

    | VInteger
    | VIntegerLit !Integer
    | VIntegerClamp !(Val a)
    | VIntegerNegate !(Val a)
    | VIntegerShow !(Val a)
    | VIntegerToDouble !(Val a)

    | VDouble
    | VDoubleLit !DhallDouble
    | VDoubleShow !(Val a)

    | VText
    | VTextLit !(VChunks a)
    | VTextAppend !(Val a) !(Val a)
    | VTextShow !(Val a)
    | VTextReplace !(Val a) !(Val a) !(Val a)

    | VDate
    | VDateLiteral Time.Day
    | VDateShow !(Val a)
    | VTime
    | VTimeLiteral Word8 Word8 Word8 Integer Int
    | VTimeShow !(Val a)
    | VTimeZone
    | VTimeZoneLiteral Time.TimeZone
    | VTimeZoneShow !(Val a)

    | VList !(Val a)
    | VListLit !(Maybe (Val a)) !(Seq (Val a))
    | VListAppend !(Val a) !(Val a)
    | VListBuild   (Val a) !(Val a)
    | VListFold    (Val a) !(Val a) !(Val a) !(Val a) !(Val a)
    | VListLength  (Val a) !(Val a)
    | VListHead    (Val a) !(Val a)
    | VListLast    (Val a) !(Val a)
    | VListIndexed (Val a) !(Val a)
    | VListReverse (Val a) !(Val a)

    | VOptional (Val a)
    | VSome (Val a)
    | VNone (Val a)
    | VRecord !(Map Text (Val a))
    | VRecordLit !(Map Text (Val a))
    | VUnion !(Map Text (Maybe (Val a)))
    | VCombine !(Maybe Text) !(Val a) !(Val a)
    | VCombineTypes !(Val a) !(Val a)
    | VPrefer !(Val a) !(Val a)
    | VMerge !(Val a) !(Val a) !(Maybe (Val a))
    | VToMap !(Val a) !(Maybe (Val a))
    | VShowConstructor !(Val a)
    | VField !(Val a) !Text
    | VInject !(Map Text (Maybe (Val a))) !Text !(Maybe (Val a))
    | VProject !(Val a) !(Either (Set Text) (Val a))
    | VAssert !(Val a)
    | VEquivalent !(Val a) !(Val a)
    | VWith !(Val a) (NonEmpty WithComponent) !(Val a)
    -- | @f@ iterated @n@ times on a neutral seed. @n >= 1@. The function is
    -- the same 'VLam' closure at every step. Quote expands this. NFLB quote
    -- keeps the frame and a spine when the unshared ink test says the tower
    -- is larger, including a frame with several holes.
    | VIter !Int !(Val a) !(Val a)
    | VEmbed a

-- | For use with "Text.Show.Functions".
deriving instance (Show a, Show (Val a -> Val a)) => Show (Val a)

(~>) :: Val a -> Val a -> Val a
(~>) a b = VHPi "_" a (\_ -> b)
{-# INLINE (~>) #-}

infixr 5 ~>

countEnvironment :: Text -> Environment a -> Int
countEnvironment x = go (0 :: Int)
  where
    go !acc Empty             = acc
    go  acc (Imports _      ) = acc
    go  acc (Skip env x'    ) = go (if x == x' then acc + 1 else acc) env
    go  acc (Extend env x' _) = go (if x == x' then acc + 1 else acc) env

-- | Instantiate a user-lambda closure.
--
-- The argument is stored in 'Extend' without an extra bang here. Forcing
-- belongs in 'vApp' (call-site @!u@), not here: 'Extend' is lazy in the
-- value, so a @forceWHNF u@ passed into 'instantiate' is only another thunk.
-- Constructor-like lambdas such as @λ(x : List a) → λ(as : List a) → [x] # as@
-- have a non-cheap binder, so @x@ stays a thunk in the list spine. A blanket
-- @!u@ here would reintroduce the Iterate O(n²) blow-up for that encoding.
--
-- Bodies that inspect the argument (arithmetic, @conv@, @quote@, …) still
-- force it when they pattern-match. 'instantiate' does not check whether the
-- variable occurs in the body (that would be slow); non-dependent @Pi@ types
-- are classified once as 'VHPi' via 'boundVarOccurs'.
instantiate :: Eq a => Closure a -> Val a -> Val a
instantiate (Closure x env t _) u = eval (Extend env x u) t
{-# INLINE instantiate #-}

-- Out-of-env variables have negative de Bruijn levels.
vVar :: Environment a -> Var -> Val a
vVar env0 (V x i0) = go env0 i0
  where
    go (Extend env x' v) i
        | x == x' =
            if i == 0 then v else go env (i - 1)
        | otherwise =
            go env i
    go (Skip env x') i
        | x == x' =
            if i == 0 then VVar x (countEnvironment x env) else go env (i - 1)
        | otherwise =
            go env i
    go (Imports _) i =
        VVar x (negate i - 1)
    go Empty i =
        VVar x (negate i - 1)

-- | Apply a function value.
--
-- The function is forced (@!t@) so we can see whether it is a lambda, a
-- builtin, or a neutral.
--
-- [Lazy 'VHLam'] Builtins and other Haskell-encoded functions. Eliminators
-- ('List/length', 'Natural/isZero', …) force the argument themselves by
-- pattern-matching. Constructors must not: 'List/build' synthesizes
--
-- @
-- cons = \\x -> \\as -> vListAppend (VListLit Nothing (pure x)) as
-- @
--
-- which is the same as the β-normal @ [x] # xs @, whose source 'ListLit' is
-- built with lazy @fmap eval@. A bang on @u@ at this call site would force
-- @x@ *before* that Haskell function ran (a lazy @\\ ~x ->@ cannot undo it).
--
-- After delayed β-normalization of unhashed Code imports (#2808), Prelude
-- @List/iterate@ is inlined still containing 'List/build'. Strict 'VHLam'
-- application then forced every @Natural/fold@ while building the spine, so
-- @List/length (iterate n …)@ became O(n²) and OOMed the Iterate benchmark
-- at @n = 300000@ (#2831).
--
-- ['VLam' and 'whnfCheapType'] User lambdas go through 'instantiate'. If the
-- binder type is 'whnfCheapType' ('Natural', 'Bool', function types, a flat
-- record of those, …), the argument is forced to WHNF *in this function*
-- (@let !u' = u@) before 'instantiate'. That is the original @vApp !t !u@
-- behaviour, gated so that @s (s (s z))@ in ChurchEval is a tight loop of
-- 'VNaturalLit's rather than a tower of @eval@ thunks. A @forceWHNF@ stored
-- in lazy 'Extend' does *not* suffice: 'vApp' would still return without
-- entering the inner application. Nested record types are not cheap (see
-- 'whnfCheapTypeNested'): classifying @λ(base : baseSchema.Type)@ must not
-- walk the k8s product on every apply (large4).
--
-- List binders stay lazy, so a user Church @cons@ @λ(x : List a) → [x] # xs@
-- does not force @x@. Do not use 'whnfCheapType' to bang 'VHLam' arguments:
-- 'List/build''s @cons@ is 'Typed' at the element type, which may be
-- 'Natural', but must still park the element without forcing it.
vApp :: Eq a => Val a -> Val a -> Val a
vApp !t u =
    case t of
        VLam ty closure
            | whnfCheapType ty -> let !u' = u in applyUserLam ty closure u'
            | otherwise        -> applyUserLam ty closure u
        VHLam _ t' -> t' u
        t'        -> VApp t' u
{-# INLINE vApp #-}

applyUserLam :: Eq a => Val a -> Closure a -> Val a -> Val a
applyUserLam ty closure u =
    case classify closure of
        ClBusy     -> VApp (VLam ty closure) u
        ClConst v  -> v
        ClId       -> u
        ClCtx      ->
            case u of
                VIter n f s | sameLam f closure -> VIter (n + 1) f s
                _ | neutralArg u -> VIter 1 (VLam ty closure) u
                _ -> instantiate closure u
        ClOther    -> instantiate closure u
{-# INLINE applyUserLam #-}

-- 'VLam' unpacks its 'Closure', so a pattern match builds a fresh Closure
-- record and a fresh 'IORef' box is not a reliable identity. The body and
-- the captured environment are the pointers 'mkClosure' stored.
sameLam :: Val a -> Closure a -> Bool
sameLam (VLam _ (Closure _ env1 body1 _)) (Closure _ env2 body2 _) =
    stableEq body1 body2 && stableEq env1 env2
sameLam _ _ = False

stableEq :: a -> a -> Bool
stableEq x y = unsafePerformIO $ do
    sx <- makeStableName x
    sy <- makeStableName y
    pure (sx == sy)
{-# NOINLINE stableEq #-}

neutralArg :: Val a -> Bool
neutralArg = \case
    VVar _ _           -> True
    VPrimVar           -> True
    VApp _ _           -> True
    VIter _ _ _        -> True
    VNaturalPlus t u   -> neutralArg t || neutralArg u
    VNaturalTimes t u  -> neutralArg t || neutralArg u
    _                  -> False

classify :: Eq a => Closure a -> Class a
classify closure@(Closure _ _ _ ref) = unsafePerformIO $ do
    seen <- readIORef ref
    case seen of
        Just ClBusy -> pure ClBusy
        Just cl     -> pure cl
        Nothing     -> do
            writeIORef ref (Just ClBusy)
            -- A fresh name each time.  Classifying an outer λ instantiates
            -- its body with a probe, and that body may classify an inner λ
            -- whose environment still holds the outer probe.  Reusing one
            -- name makes the inner λ look like the identity.
            i <- atomicModifyIORef' probeNames (\n -> let n' = n + 1 in (n', n'))
            let probe = Text.pack ("\0p" ++ show i)
            -- Applying a captured function walks that function's value.
            -- A fold builds a chain of such closures; classifying each one
            -- by instantiating it is quadratic.  Full application still
            -- reduces the chain.
            let Closure x _ body _ = closure
                -- Any captured application stays 'ClOther'. Classifying it
                -- instantiates the captured value, and a fold's accumulator
                -- is a chain of those, so the walk is quadratic. Applying the
                -- closure still reduces the chain one step at a time.
                cl | appliesCaptured x body = ClOther
                   | otherwise = computeClass probe closure
            writeIORef ref (Just cl)
            pure cl
{-# NOINLINE classify #-}

-- | @f a@ where @f@ is a variable other than this λ's binder.  That variable
-- is either captured or bound by an inner λ; either way, instantiating the
-- body can walk a large value.
appliesCaptured :: Text -> Expr s a -> Bool
appliesCaptured binder = go
  where
    go (App (Var (V name _)) a) = name /= binder || go a
    go (App f a)                = go f || go a
    go (Annot e t)              = go e || go t
    go (Note _ e)               = go e
    go _                        = False

probeNames :: IORef Int
probeNames = unsafePerformIO (newIORef 0)
{-# NOINLINE probeNames #-}

computeClass :: Eq a => Text -> Closure a -> Class a
computeClass probe closure =
    let Closure x _ body _ = closure
        -- The argument is unused. Keep the value; do not quote it. A wide
        -- record or long list used to be re-evaluated on every apply once
        -- classification refused to quote it.
        bodyVal = instantiate closure (VVar probe 0)
    in  if not (mentionsVar x body)
            then ClConst bodyVal
        else if returnsFunction bodyVal || embedsIter bodyVal
            -- Quoting a λ walks its body.  A fold accumulator is a chain of
            -- those, and a list element may be a 'VIter' whose quote expands
            -- to size @n@.  Either walk is quadratic across a fold, so skip
            -- it.  Applying the closure still reduces one step at a time.
            then ClOther
            else classifyQuoted probe bodyVal (quote (Bind EmptyNames probe) bodyVal)

-- | A value whose quote would expand an iteration or walk a long list.
-- Classification only needs to know the body is not a small inert frame.
embedsIter :: Val a -> Bool
embedsIter = \case
    VIter n _ _ -> n > 4
    VListLit _ xs ->
        -- The head of a 'List/iterate' spine is the seed. Large iterations
        -- sit further along the list; quoting those is quadratic.
        Sequence.length xs > 8 || case Sequence.viewl xs of
            y :< _ -> embedsIter y
            _      -> False
    VListAppend t u -> embedsIter t || embedsIter u
    VSome t -> embedsIter t
    -- Quoting a wide record just to classify the λ is the large4/large1
    -- tax. The body is still applied one step at a time.
    VRecordLit m -> Map.size m > 8
    VRecord m -> Map.size m > 8
    _ -> False

classifyQuoted :: Eq a => Text -> Val a -> Expr Void a -> Class a
classifyQuoted probe bodyVal bodyExpr
    | not (mentionsVar probe bodyExpr) = ClConst bodyVal
    | bodyExpr == Var (V probe 0) = ClId
    | inertVar probe bodyExpr && suspendable bodyVal = ClCtx
    | otherwise = ClOther

returnsFunction :: Val a -> Bool
returnsFunction = \case
    VLam _ _   -> True
    VHLam _ _  -> True
    VPi _ _    -> True
    VHPi _ _ _ -> True
    _          -> False

-- | WHNF forms that are safe to hide behind 'VIter'.
suspendable :: Val a -> Bool
suspendable = \case
    VNaturalPlus _ _ -> True
    VNaturalTimes _ _ -> True
    VListAppend _ _ -> True
    VTextAppend _ _ -> True
    VApp _ _ -> True
    -- Stuck scrutinees and record frames. 'inertVar' still rejects a hole
    -- that would fire a builtin or a β-redex.
    VBoolIf _ _ _ -> True
    VNaturalIsZero _ -> True
    VNaturalEven _ -> True
    VNaturalOdd _ -> True
    VField _ _ -> True
    VProject _ _ -> True
    VRecord _ -> True
    VRecordLit _ -> True
    VSome _ -> True
    -- One step may itself be an iteration of a captured context. The expanded
    -- quote is what 'inertVar' checks; this only allows that step to suspend.
    VIter _ _ _ -> True
    _ -> False

mentionsVar :: Text -> Expr s a -> Bool
mentionsVar name = go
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
    go e = any go (toListOf Syntax.subExpressions e)

-- | The variable occurs, and only where substituting a neutral cannot fire a
-- builtin or a β-redex in this one step.
inertVar :: Text -> Expr s a -> Bool
inertVar name = go
  where
    go (Var _) = True
    go (App f a) = not (mentionsVar name f) && go a
    go (NaturalPlus a b) = go a && go b
    go (NaturalTimes a b) = go a && go b
    go (ListAppend a b) = go a && go b
    go (TextAppend a b) = go a && go b
    go (BoolIf a b c) = go a && go b && go c
    go (Field e _) = go e
    go (Project e (Left _)) = go e
    go (Project e (Right t)) = go e && go t
    go (ListLit t xs) = all go (toList t) && all go (toList xs)
    go (Some a) = go a
    go (Annot a b) = go a && go b
    go (TextLit (Chunks xs _)) = all (go . snd) xs
    go (Lam _ fb b) =
        go (functionBindingAnnotation fb)
            && (functionBindingVariable fb == name || go b)
    go (Pi _ x a b) = go a && (x == name || go b)
    go (Record m) = all (go . recordFieldValue) m
    go (RecordLit m) = all (go . recordFieldValue) m
    go e
        | mentionsVar name e = False
        | otherwise          = True

-- | An application spine of the same closure as @f@, @n@ deep. Comparing a
-- 'VIter' with that spine does not substitute the frame.
peelSpine :: Int -> Val a -> Val a -> Maybe (Val a)
peelSpine n _ t | n <= 0 = Just t
peelSpine n f@(VLam _ closure) (VApp g a)
    | sameLam g closure = peelSpine (n - 1) f a
peelSpine _ _ _ = Nothing

expandIter :: Eq a => Int -> Val a -> Val a -> Val a
expandIter 0 _ s = s
expandIter n f@(VLam _ closure) s =
    -- The seed may itself be an iteration of a different frame (a fold of
    -- several ClCtx steps).  Expand that before substituting, so one step
    -- sees the reduced argument.  'conv' compares the expanded value; leaving
    -- the inner 'VIter' in place splits text and list chunks away from the
    -- fully reduced side.
    instantiate closure (expandIter (n - 1) f (forceIter s))
expandIter _ _ _ = error errorMsg

forceIter :: Eq a => Val a -> Val a
forceIter (VIter n f s) = expandIter n f s
forceIter v = v

-- | @Natural/fold n natural succ zero@ when one step does not simplify.
--
-- A neutral seed always suspends. A concrete list seed suspends too when
-- the step is inert: the iteration is a spine, and unrolling it here would
-- make @List/length@ of @List/iterate@ quadratic. Forcing the 'VIter'
-- (quote, conv, a list eliminator) still expands to the β-result.
-- A step that computes on a scalar (@+ 1@, identity) is not suspended.
delayedIter :: Eq a => Integer -> Val a -> Val a -> Val a -> Maybe (Val a)
delayedIter steps natural succ zero
    | steps < 2 = Nothing
    | steps > fromIntegral (maxBound :: Int) = Nothing
    | not (neutralArg zero) && not (listSpine natural) = Nothing
    | otherwise = case succ of
        VLam ty closure
            | ClCtx <- classify closure ->
                Just (VIter (fromIntegral steps) (VLam ty closure) zero)
        _ -> Nothing

-- | List accumulators. An inert step only grows the spine.
listSpine :: Val a -> Bool
listSpine (VList _) = True
listSpine _ = False

vPrefer :: Eq a => Environment a -> Val a -> Val a -> Val a
vPrefer env t u =
    case (t, u) of
        (VRecordLit m, u') | null m ->
            u'
        (t', VRecordLit m) | null m ->
            t'
        (VRecordLit m, VRecordLit m') ->
            VRecordLit (Map.union m' m)
        (t', u') | conv env t' u' ->
            t'
        (t', u') ->
            VPrefer t' u'
{-# INLINE vPrefer #-}

vCombine :: Maybe Text -> Val a -> Val a -> Val a
vCombine mk t u =
    case (t, u) of
        (VRecordLit m, u') | null m ->
            u'
        (t', VRecordLit m) | null m ->
            t'
        (VRecordLit m, VRecordLit m') ->
            VRecordLit (Map.unionWith (vCombine Nothing) m m')
        (t', u') ->
            VCombine mk t' u'

vCombineTypes :: Val a -> Val a -> Val a
vCombineTypes t u =
    case (t, u) of
        (VRecord m, u') | null m ->
            u'
        (t', VRecord m) | null m ->
            t'
        (VRecord m, VRecord m') ->
            VRecord (Map.unionWith vCombineTypes m m')
        (t', u') ->
            VCombineTypes t' u'

vListAppend :: Val a -> Val a -> Val a
vListAppend t u =
    case (t, u) of
        (VListLit _ xs, u') | null xs ->
            u'
        (t', VListLit _ ys) | null ys ->
            t'
        (VListLit t' xs, VListLit _ ys) ->
            VListLit t' (xs <> ys)
        (t', u') ->
            VListAppend t' u'
{-# INLINE vListAppend #-}

vNaturalPlus :: Val a -> Val a -> Val a
vNaturalPlus t u =
    case (t, u) of
        (VNaturalLit 0, u') ->
            u'
        (t', VNaturalLit 0) ->
            t'
        (VNaturalLit m, VNaturalLit n) ->
            VNaturalLit (m + n)
        (t', u') ->
            VNaturalPlus t' u'
{-# INLINE vNaturalPlus #-}

vField :: Eq a => Val a -> Text -> Val a
vField t0 k = go (forceIter t0)
  where
    go = \case
        VUnion m -> case Map.lookup k m of
            Just (Just _) -> VPrim $ \ ~u -> VInject m k (Just u)
            Just Nothing  -> VInject m k Nothing
            _             -> error errorMsg
        VRecordLit m
            | Just v <- Map.lookup k m -> v
            | otherwise -> error errorMsg
        VProject t _ -> go t
        VPrefer (VRecordLit m) r -> case Map.lookup k m of
            Just v -> VField (VPrefer (singletonVRecordLit v) r) k
            Nothing -> go r
        VPrefer l (VRecordLit m) -> case Map.lookup k m of
            Just v -> v
            Nothing -> go l
        VCombine mk (VRecordLit m) r -> case Map.lookup k m of
            Just v -> VField (VCombine mk (singletonVRecordLit v) r) k
            Nothing -> go r
        VCombine mk l (VRecordLit m) -> case Map.lookup k m of
            Just v -> VField (VCombine mk l (singletonVRecordLit v)) k
            Nothing -> go l
        t -> VField t k

    singletonVRecordLit v = VRecordLit (Map.singleton k v)
{-# INLINE vField #-}

vTextReplace :: Text -> Val a -> Text -> VChunks a
vTextReplace needle replacement haystack = go haystack
  where
    go t
        | Text.null suffix = VChunks [] t
        | otherwise =
            let remainder = Text.drop (Text.length needle) suffix

                rest = go remainder

            in  case replacement of
                    VTextLit replacementChunks ->
                        VChunks [] prefix <> replacementChunks <> rest
                    _ ->
                        VChunks [(prefix, replacement)] "" <> rest
      where
        (prefix, suffix) = Text.breakOn needle t

vProjectByFields :: Eq a => Environment a -> Val a -> Set Text -> Val a
vProjectByFields env t ks =
    if null ks
        then VRecordLit mempty
        else case t of
            VRecordLit kvs ->
                let kvs' = Map.restrictKeys kvs (Dhall.Set.toSet ks)
                in  VRecordLit kvs'
            VProject t' _ ->
                vProjectByFields env t' ks
            VPrefer l (VRecordLit kvs) ->
                let ksSet = Dhall.Set.toSet ks

                    kvs' = Map.restrictKeys kvs ksSet

                    ks' =
                        Dhall.Set.fromSet
                            (Data.Set.difference ksSet (Map.keysSet kvs'))

                in  vPrefer env (vProjectByFields env l ks') (VRecordLit kvs')
            t' ->
                VProject t' (Left ks)

vWith :: Val a -> NonEmpty WithComponent -> Val a -> Val a
vWith (VRecordLit kvs) (WithLabel k  :| []     ) v = VRecordLit (Map.insert k  v  kvs)
vWith (VRecordLit kvs) (WithLabel k₀ :| k₁ : ks) v = VRecordLit (Map.insert k₀ e₂ kvs)
  where
    e₁ =
        case Map.lookup k₀ kvs of
            Nothing  -> VRecordLit mempty
            Just e₁' -> e₁'

    e₂ = vWith e₁ (k₁ :| ks) v
vWith (VNone _T) (WithQuestion :| _      ) _ = VNone _T
vWith (VSome  _) (WithQuestion :| []     ) v = VSome v
vWith (VSome  t) (WithQuestion :| k₁ : ks) v = VSome (vWith t (k₁ :| ks) v)
vWith e₀ ks v₀ = VWith e₀ ks v₀

-- | Val-level counterpart of @Dhall.Normalize.boundedType@.
--
-- Decides the 'Natural/fold' *shortcut* (see the @NaturalFold@ case of
-- 'eval'): conversion @succ acc ≡ acc@ is only cheap on small types.
--
-- * 'True' — Natural/Integer/Text/Bool/Double, Optional of those,
--   records/unions of those. The fold may stop early via @succ acc ≡ acc@.
-- * 'False' — lists, functions, and mixed records. The fold still uses
--   'forceAccWHNF' each step, but does not run 'conv'.
boundedType :: Val a -> Bool
boundedType = \case
    VBool       -> True
    VNatural    -> True
    VInteger    -> True
    VDouble     -> True
    VText       -> True
    VList _     -> False
    VOptional t -> boundedType t
    VRecord m   -> all boundedType m
    VUnion m    -> all (all boundedType) m
    _           -> False

-- | Types whose WHNF is a lambda or a small primitive. Used to decide
-- whether 'vApp' bangs a 'VLam' argument (not used by 'Natural/fold').
--
-- Functions are included: WHNF is 'VLam'/'VHLam'. Lists are not: a user
-- Church @cons@ @λ(x : List a) → [x] # xs@ must park @x@ without forcing
-- it.
--
-- Records and unions are cheap only one field-level deep: every immediate
-- field or payload must be 'whnfCheapTypeNested'. That bangs ListBench
-- @λ(p : { next : Natural, rest : list → list })@ without walking nested
-- products such as large4 @baseSchema.Type@ on every apply.
whnfCheapType :: Val a -> Bool
whnfCheapType = \case
    VRecord m   -> all whnfCheapTypeNested m
    VUnion m    -> all (all whnfCheapTypeNested) m
    VOptional t -> whnfCheapType t
    t           -> whnfCheapTypeNested t

-- | Leaves of 'whnfCheapType': primitives, function types, and 'Optional' of
-- those. A nested 'VRecord'/'VUnion' is not cheap — do not recurse.
whnfCheapTypeNested :: Val a -> Bool
whnfCheapTypeNested = \case
    VBool       -> True
    VNatural    -> True
    VInteger    -> True
    VDouble     -> True
    VText       -> True
    VPi _ _     -> True
    VHPi _ _ _  -> True
    VOptional t -> whnfCheapTypeNested t
    _           -> False
{-# INLINE whnfCheapTypeNested #-}

-- | Force a 'Natural/fold' accumulator far enough that the next step does
-- not see a thunk tower, without forcing list *elements* or list-typed
-- record fields.
--
-- Matching a 'VListLit' already bangs the 'Seq' spine (@<>@ is O(log n)).
-- Matching a 'VRecordLit' does *not* force fields: 'Dhall.Map' stores an
-- unbanged inner 'Data.Map'. This walks fields whose *type* is not a list
-- (ListBench @next : Natural@, @rest : list → list@). List-typed fields are
-- left as thunks: IterateAlt's @next : List Natural@ is not needed by
-- @List/length@ of the outer spine, and forcing it built lists of length
-- @1..n@. Does not enter 'VLam'/'VHLam' bodies.
--
-- The first argument is the accumulator type from 'Natural/fold' (so we can
-- skip list fields without matching the value, which would force a 'Seq').
--
-- Not inlined into 'eval': the walker is a 'VRecordLit' fold, and inlining it
-- into the 'NaturalFold' branch bloated 'eval' enough to regress large5
-- (128 copies of a large record, no 'Natural/fold' in the tree).
forceAccWHNF :: Val a -> Val a -> Val a
forceAccWHNF accTy !v =
    case (accTy, v) of
        (VRecord tm, VRecordLit vm) ->
            let !_ = Map.foldMapWithKey (seqField tm) vm
            in  v
        (VOptional t, VSome x) ->
            let !x' = forceAccWHNF t x
            in  VSome x'
        _ ->
            v
{-# NOINLINE forceAccWHNF #-}

-- | @()@ if this record field should stay a thunk ('VList'); otherwise
-- force it with 'forceAccWHNF'. Must not pattern-match a list field: that
-- would bang the 'Seq' spine.
seqField :: Map Text (Val a) -> Text -> Val a -> ()
seqField tm k x =
    case Map.lookup k tm of
        Just fty | skipListField fty -> ()
        Just fty -> forceAccWHNF fty x `seq` ()
        Nothing  -> ()

skipListField :: Val a -> Bool
skipListField = \case
    VList _     -> True
    VOptional t -> skipListField t
    _           -> False
{-# INLINE skipListField #-}

eval :: forall a. Eq a => Environment a -> Expr Void a -> Val a
eval !env t0 =
    case t0 of
        Const k ->
            VConst k
        Var v ->
            vVar env v
        Lam _ (FunctionBinding { functionBindingVariable = x, functionBindingAnnotation = a }) t ->
            VLam (eval env a) (mkClosure x env t)
        Pi _ x a b ->
            -- Classify once: non-dependent Pis become lazy VHPi so applying
            -- the type during type-checking does not force an unused argument
            -- (e.g. @List a → List b@).  Dependent Pis stay as VPi closures.
            let !a' = eval env a
            in  if boundVarOccurs x 0 b
                then VPi a' (mkClosure x env b)
                else VHPi x a' (\_ -> eval (Skip env x) b)
        App t u ->
            vApp (eval env t) (eval env u)
        Let (Binding _ x _ _mA _ a) b ->
            -- `Extend` is lazy in the bound `Val`, so an unused let is not
            -- evaluated. `!env'` only forces the environment spine.
            let !env' = Extend env x (eval env a)
            in  eval env' b
        Annot t _ ->
            eval env t
        Bool ->
            VBool
        BoolLit b ->
            VBoolLit b
        BoolAnd t u ->
            case (eval env t, eval env u) of
                (VBoolLit True, u')       -> u'
                (VBoolLit False, _)       -> VBoolLit False
                (t', VBoolLit True)       -> t'
                (_ , VBoolLit False)      -> VBoolLit False
                (t', u') | conv env t' u' -> t'
                (t', u')                  -> VBoolAnd t' u'
        BoolOr t u ->
            case (eval env t, eval env u) of
                (VBoolLit False, u')      -> u'
                (VBoolLit True, _)        -> VBoolLit True
                (t', VBoolLit False)      -> t'
                (_ , VBoolLit True)       -> VBoolLit True
                (t', u') | conv env t' u' -> t'
                (t', u')                  -> VBoolOr t' u'
        BoolEQ t u ->
            case (eval env t, eval env u) of
                (VBoolLit True, u')       -> u'
                (t', VBoolLit True)       -> t'
                (VBoolLit b, VBoolLit c)  -> VBoolLit (b == c)
                (t', u') | conv env t' u' -> VBoolLit True
                (t', u')                  -> VBoolEQ t' u'
        BoolNE t u ->
            case (eval env t, eval env u) of
                (VBoolLit False, u')      -> u'
                (t', VBoolLit False)      -> t'
                (VBoolLit b, VBoolLit c)  -> VBoolLit (b /= c)
                (t', u') | conv env t' u' -> VBoolLit False
                (t', u')                  -> VBoolNE t' u'
        BoolIf b t f ->
            case (eval env b, eval env t, eval env f) of
                (VBoolLit True,  t', _ )            -> t'
                (VBoolLit False, _ , f')            -> f'
                (b', VBoolLit True, VBoolLit False) -> b'
                (_, t', f') | conv env t' f'        -> t'
                (b', t', f')                        -> VBoolIf b' t' f'
        Bytes ->
            VBytes
        BytesLit b ->
            VBytesLit b
        Natural ->
            VNatural
        NaturalLit n ->
            VNaturalLit n
        NaturalFold ->
            VPrim $ \n ->
            VPrim $ \natural ->
            VPrim $ \succ ->
            VPrim $ \zero ->
            let inert = VNaturalFold n natural succ zero
            in  case zero of
                VPrimVar -> inert
                _ -> case succ of
                    VPrimVar -> inert
                    _ -> case natural of
                        VPrimVar -> inert
                        _ -> case n of
                            VNaturalLit n' ->
                                -- Use an `Integer` for the loop, due to the
                                -- following issue:
                                --
                                -- https://github.com/ghcjs/ghcjs/issues/782
                                --
                                -- Bang `next` with `forceAccWHNF` at the fold
                                -- type: list spines; non-list record fields
                                -- (ListBench Naturals). List-typed record
                                -- fields stay lazy (IterateAlt inner lists).
                                -- Lazy `VHLam` cons / list-binder `VLam` keep
                                -- Iterate *elements* unforced (#2831). An
                                -- inert step on a list accumulator is a
                                -- 'VIter' spine ('delayedIter'), not an
                                -- unrolled element. The `succ acc ≡ acc`
                                -- shortcut stays `boundedType`-only.
                                let steps = fromIntegral n' :: Integer
                                in  case delayedIter steps natural succ zero of
                                        Just v -> v
                                        Nothing
                                            | boundedType natural -> shortcutFold steps
                                            | otherwise -> strictFold steps
                              where
                                shortcutFold = go zero
                                  where
                                    go !acc 0 = acc
                                    go !acc m =
                                        let !next = forceAccWHNF natural (vApp succ acc)
                                        in  if conv env next acc
                                            then acc
                                            else go next (m - 1)
                                strictFold = go zero
                                  where
                                    go !acc 0 = acc
                                    go !acc m =
                                        let !next = forceAccWHNF natural (vApp succ acc)
                                        in  go next (m - 1)
                            _ -> inert
        NaturalBuild ->
            VPrim $ \case
                VPrimVar ->
                    VNaturalBuild VPrimVar
                t ->       t
                    `vApp` VNatural
                    `vApp` VHLam (Typed "n" VNatural) (\n -> vNaturalPlus n (VNaturalLit 1))
                    `vApp` VNaturalLit 0

        NaturalIsZero -> VPrim $ \case
            VNaturalLit n -> VBoolLit (n == 0)
            n             -> VNaturalIsZero n
        NaturalEven -> VPrim $ \case
            VNaturalLit n -> VBoolLit (even n)
            n             -> VNaturalEven n
        NaturalOdd -> VPrim $ \case
            VNaturalLit n -> VBoolLit (odd n)
            n             -> VNaturalOdd n
        NaturalToInteger -> VPrim $ \case
            VNaturalLit n -> VIntegerLit (fromIntegral n)
            n             -> VNaturalToInteger n
        NaturalShow -> VPrim $ \case
            VNaturalLit n -> VTextLit (VChunks [] (Text.pack (show n)))
            n             -> VNaturalShow n
        NaturalSubtract -> VPrim $ \case
            VNaturalLit 0 ->
                VHLam NaturalSubtractZero id
            x@(VNaturalLit m) ->
                VPrim $ \case
                    VNaturalLit n
                        | n >= m ->
                            -- Use an `Integer` for the subtraction, due to the
                            -- following issue:
                            --
                            -- https://github.com/ghcjs/ghcjs/issues/782
                            VNaturalLit (fromIntegral (subtract (fromIntegral m :: Integer) (fromIntegral n :: Integer)))
                        | otherwise -> VNaturalLit 0
                    y -> VNaturalSubtract x y
            x ->
                VPrim $ \case
                    VNaturalLit 0    -> VNaturalLit 0
                    y | conv env x y -> VNaturalLit 0
                    y                -> VNaturalSubtract x y
        NaturalPlus t u ->
            vNaturalPlus (eval env t) (eval env u)
        NaturalTimes t u ->
            case (eval env t, eval env u) of
                (VNaturalLit 1, u'           ) -> u'
                (t'           , VNaturalLit 1) -> t'
                (VNaturalLit 0, _            ) -> VNaturalLit 0
                (_            , VNaturalLit 0) -> VNaturalLit 0
                (VNaturalLit m, VNaturalLit n) -> VNaturalLit (m * n)
                (t'           , u'           ) -> VNaturalTimes t' u'
        Integer ->
            VInteger
        IntegerLit n ->
            VIntegerLit n
        IntegerClamp ->
            VPrim $ \case
                VIntegerLit n
                    | 0 <= n    -> VNaturalLit (fromInteger n)
                    | otherwise -> VNaturalLit 0
                n -> VIntegerClamp n
        IntegerNegate ->
            VPrim $ \case
                VIntegerLit n -> VIntegerLit (negate n)
                n             -> VIntegerNegate n
        IntegerShow ->
            VPrim $ \case
                VIntegerLit n
                    | 0 <= n    -> VTextLit (VChunks [] (Text.pack ('+':show n)))
                    | otherwise -> VTextLit (VChunks [] (Text.pack (show n)))
                n -> VIntegerShow n
        IntegerToDouble ->
            VPrim $ \case
                VIntegerLit n -> VDoubleLit (DhallDouble (read (show n)))
                -- `(read . show)` is used instead of `fromInteger`
                -- because `read` uses the correct rounding rule.
                -- See https://gitlab.haskell.org/ghc/ghc/issues/17231.
                n             -> VIntegerToDouble n
        Double ->
            VDouble
        DoubleLit n ->
            VDoubleLit n
        DoubleShow ->
            VPrim $ \case
                VDoubleLit (DhallDouble n) -> VTextLit (VChunks [] (Text.pack (show n)))
                n                          -> VDoubleShow n
        Text ->
            VText
        TextLit cs ->
            case evalChunks cs of
                VChunks [("", t)] "" -> t
                vcs                  -> VTextLit vcs
        TextAppend t u ->
            eval env (TextLit (Chunks [("", t), ("", u)] ""))
        TextShow ->
            VPrim $ \case
                VTextLit (VChunks [] x) -> VTextLit (VChunks [] (textShow x))
                t                       -> VTextShow t
        TextReplace ->
            VPrim $ \needle ->
            let hLamInfo0 = case needle of
                    VTextLit (VChunks [] "") -> TextReplaceEmpty
                    _                        -> Prim

            in  VHLam hLamInfo0 $ \replacement ->
            let hLamInfo1 = case needle of
                    VTextLit (VChunks [] "") ->
                        TextReplaceEmptyArgument replacement
                    _ ->
                        Prim
            in  VHLam hLamInfo1 $ \haystack ->
                    case needle of
                        VTextLit (VChunks [] "") ->
                            haystack

                        VTextLit (VChunks [] needleText) ->
                            case haystack of
                                VTextLit (VChunks [] haystackText) ->
                                    case replacement of
                                        VTextLit (VChunks [] replacementText) ->
                                            VTextLit $ VChunks []
                                                (Text.replace
                                                    needleText
                                                    replacementText
                                                    haystackText
                                                )
                                        _ ->
                                            VTextLit
                                                (vTextReplace
                                                    needleText
                                                    replacement
                                                    haystackText
                                                )
                                _ ->
                                    VTextReplace needle replacement haystack
                        _ ->
                            VTextReplace needle replacement haystack
        Date ->
            VDate
        DateLiteral d ->
            VDateLiteral d
        DateShow ->
            VPrim $ \case
                VDateLiteral d -> VTextLit (VChunks [] (dateShow d))
                t              -> VDateShow t
        Time ->
            VTime
        TimeLiteral hh mm ss frac p ->
            VTimeLiteral hh mm ss frac p
        TimeShow ->
            VPrim $ \case
                VTimeLiteral hh mm ss frac p -> VTextLit (VChunks [] (timeShow hh mm ss frac p))
                t                            -> VTimeShow t
        TimeZone ->
            VTimeZone
        TimeZoneLiteral z ->
            VTimeZoneLiteral z
        TimeZoneShow ->
            VPrim $ \case
                VTimeZoneLiteral d -> VTextLit (VChunks [] (timezoneShow d))
                t                  -> VTimeZoneShow t
        List ->
            VPrim VList
        ListLit ma ts ->
            VListLit (fmap (eval env) ma) (fmap (eval env) ts)
        ListAppend t u ->
            vListAppend (eval env t) (eval env u)
        ListBuild ->
            VPrim $ \a ->
            VPrim $ \case
                VPrimVar ->
                    VListBuild a VPrimVar
                t ->       t
                    `vApp` VList a
                    -- Constructor: must not force `x`. Laziness is `vApp`'s
                    -- `VHLam` branch (a `~x` pattern here cannot undo `vApp !u`).
                    `vApp` VHLam (Typed "a" a) (\x ->
                           VHLam (Typed "as" (VList a)) (\as ->
                           vListAppend (VListLit Nothing (pure x)) as))
                    `vApp` VListLit (Just (VList a)) mempty

        ListFold ->
            VPrim $ \a ->
            VPrim $ \as ->
            VPrim $ \list ->
            VPrim $ \cons ->
            VPrim $ \nil ->
            let inert = VListFold a as list cons nil
            in  case nil of
                VPrimVar -> inert
                _ -> case cons of
                    VPrimVar -> inert
                    _ -> case list of
                        VPrimVar -> inert
                        _ -> case a of
                            VPrimVar -> inert
                            _ -> case forceIter as of
                                VListLit _ as' ->
                                    foldr' (\x b -> cons `vApp` x `vApp` b) nil as'
                                _ -> inert
        ListLength ->
            VPrim $ \ a ->
            VPrim $ \as -> case forceIter as of
                VListLit _ xs -> VNaturalLit (fromIntegral (Sequence.length xs))
                as'           -> VListLength a as'
        ListHead ->
            VPrim $ \ a ->
            VPrim $ \as0 -> case forceIter as0 of
                VListLit _ as ->
                    case Sequence.viewl as of
                        y :< _ -> VSome y
                        _      -> VNone a
                as ->
                    VListHead a as
        ListLast ->
            VPrim $ \ a ->
            VPrim $ \as0 -> case forceIter as0 of
                VListLit _ as ->
                    case Sequence.viewr as of
                        _ :> t -> VSome t
                        _      -> VNone a
                as -> VListLast a as
        ListIndexed ->
            VPrim $ \ a ->
            VPrim $ \as0 -> case forceIter as0 of
                VListLit _ as ->
                    let a' =
                            if null as
                            then Just (VList (VRecord (Map.unorderedFromList [("index", VNatural), ("value", a)])))
                            else Nothing

                        as' =
                            Sequence.mapWithIndex
                                (\i t ->
                                    VRecordLit
                                        (Map.unorderedFromList
                                            [ ("index", VNaturalLit (fromIntegral i))
                                            , ("value", t)
                                            ]
                                        )
                                )
                                as

                        in  VListLit a' as'
                t ->
                    VListIndexed a t
        ListReverse ->
            VPrim $ \ ~a ->
            VPrim $ \as0 -> case forceIter as0 of
                VListLit t as | null as ->
                    VListLit t as
                VListLit _ as ->
                    VListLit Nothing (Sequence.reverse as)
                t ->
                    VListReverse a t
        Optional ->
            VPrim VOptional
        Some t ->
            VSome (eval env t)
        None ->
            VPrim $ \ ~a -> VNone a
        Record kts ->
            VRecord (Map.sort (eval env . recordFieldValue <$> kts))
        RecordLit kts ->
            VRecordLit (Map.sort (eval env . recordFieldValue <$> kts))
        Union kts ->
            VUnion (Map.sort (fmap (fmap (eval env)) kts))
        Combine _ mk t u ->
            vCombine mk (eval env t) (eval env u)
        CombineTypes _ t u ->
            vCombineTypes (eval env t) (eval env u)
        Prefer _ _ t u ->
            vPrefer env (eval env t) (eval env u)
        RecordCompletion t u ->
            eval env (Annot (Prefer mempty PreferFromCompletion (Field t def) u) (Field t typ))
          where
            def = Syntax.makeFieldSelection "default"
            typ = Syntax.makeFieldSelection "Type"
        Merge x y ma ->
            case (eval env x, eval env y, fmap (eval env) ma) of
                (VRecordLit m, VInject _ k mt, _)
                    | Just f <- Map.lookup k m -> maybe f (vApp f) mt
                    | otherwise                -> error errorMsg
                (VRecordLit m, VSome t, _)
                    | Just f <- Map.lookup "Some" m -> vApp f t
                    | otherwise                     -> error errorMsg
                (VRecordLit m, VNone _, _)
                    | Just t <- Map.lookup "None" m -> t
                    | otherwise                     -> error errorMsg
                (x', y', ma') -> VMerge x' y' ma'
        ToMap x ma ->
            case (eval env x, fmap (eval env) ma) of
                (VRecordLit m, ma'@(Just _)) | null m ->
                    VListLit ma' Sequence.empty
                (VRecordLit m, _) ->
                    let entry (k, v) =
                            VRecordLit
                                (Map.unorderedFromList
                                    [ ("mapKey", VTextLit $ VChunks [] k)
                                    , ("mapValue", v)
                                    ]
                                )

                        s = (Sequence.fromList . map entry . Map.toAscList) m

                    in  VListLit Nothing s
                (x', ma') ->
                    VToMap x' ma'
        ShowConstructor x ->
            case eval env x of
                VInject m k _
                    | Just _ <- Map.lookup k m -> VTextLit (VChunks [] k)
                    | otherwise                -> error errorMsg
                VSome _ -> VTextLit (VChunks [] "Some")
                VNone _ -> VTextLit (VChunks [] "None")
                x' -> VShowConstructor x'
        Field t (Syntax.fieldSelectionLabel -> k) ->
            vField (eval env t) k
        Project t (Left ks) ->
            vProjectByFields env (eval env t) (Dhall.Set.sort (Dhall.Set.fromList ks))
        Project t (Right e) ->
            case eval env e of
                VRecord kts ->
                    vProjectByFields env (eval env t) (Dhall.Set.fromSet (Map.keysSet kts))
                e' ->
                    VProject (eval env t) (Right e')
        Assert t ->
            VAssert (eval env t)
        Equivalent _ t u ->
            VEquivalent (eval env t) (eval env u)
        With e₀ ks v ->
            vWith (eval env e₀) ks (eval env v)
        Note _ e ->
            eval env e
        ImportAlt t _ ->
            eval env t
        Embed a ->
            embedded env a
  where
    evalChunks :: Chunks Void a -> VChunks a
    evalChunks (Chunks xys z) = foldr' cons nil xys
      where
        cons (x, t) vcs =
            case eval env t of
                VTextLit vcs' -> VChunks [] x <> vcs' <> vcs
                t'            -> VChunks [(x, t')] mempty <> vcs

        nil = VChunks [] z
    {-# INLINE evalChunks #-}

eqListBy :: (a -> a -> Bool) -> [a] -> [a] -> Bool
eqListBy f = go
  where
    go (x:xs) (y:ys) | f x y = go xs ys
    go [] [] = True
    go _  _  = False
{-# INLINE eqListBy #-}

eqMapsBy :: Ord k => (v -> v -> Bool) -> Map k v -> Map k v -> Bool
eqMapsBy f mL mR =
    Map.size mL == Map.size mR
    && eqListBy eq (Map.toAscList mL) (Map.toAscList mR)
  where
    eq (kL, vL) (kR, vR) = kL == kR && f vL vR
{-# INLINE eqMapsBy #-}

eqMaybeBy :: (a -> a -> Bool) -> Maybe a -> Maybe a -> Bool
eqMaybeBy f = go
  where
    go (Just x) (Just y) = f x y
    go Nothing  Nothing  = True
    go _        _        = False
{-# INLINE eqMaybeBy #-}

-- | Utility that powers the @Text/show@ built-in
textShow :: Text -> Text
textShow text = "\"" <> Text.concatMap f text <> "\""
  where
    f '"'  = "\\\""
    f '$'  = "\\u0024"
    f '\\' = "\\\\"
    f '\b' = "\\b"
    f '\n' = "\\n"
    f '\r' = "\\r"
    f '\t' = "\\t"
    f '\f' = "\\f"
    f c | c <= '\x1F' = Text.pack (Printf.printf "\\u%04x" (Data.Char.ord c))
        | otherwise   = Text.singleton c

-- | Utility that powers the @Date/show@ built-in
dateShow :: Day -> Text
dateShow = Text.pack . Time.formatTime Time.defaultTimeLocale "%0Y-%m-%d"

-- | Utility that powers the @Time/show@ built-in
timeShow :: Word8 -> Word8 -> Word8 -> Integer -> Int -> Text
timeShow hh mm ss fraction precision =
    Text.pack (Printf.printf "%02d:%02d:%02d" hh mm ss <> suffix)
  where
    suffix
        | precision == 0 = ""
        | otherwise      = Printf.printf ".%0*d" precision fraction

-- | Utility that powers the @TimeZone/show@ built-in
timezoneShow :: TimeZone -> Text
timezoneShow = Text.pack . Time.formatTime Time.defaultTimeLocale "%Ez"

conv :: forall a. Eq a => Environment a -> Val a -> Val a -> Bool
conv !env t0 t0' =
    case (t0, t0') of
        (VIter n f s, VIter n' f' s')
            | n == n' && conv env f f' && conv env s s' -> True
            -- Different frames can still be the same iteration. Expand;
            -- a matching spine was already handled by the single-sided case.
            | otherwise ->
                conv env (expandIter n f s) (expandIter n' f' s')
        (VIter n f s, t') ->
            case peelSpine n f t' of
                Just s' -> conv env s s'
                Nothing -> conv env (expandIter n f s) t'
        (t, VIter n f s) ->
            case peelSpine n f t of
                Just s' -> conv env s' s
                Nothing -> conv env t (expandIter n f s)
        (VConst k, VConst k') ->
            k == k'
        (VVar x i, VVar x' i') ->
            x == x' && i == i'
        (VLam _ (freshClosure -> (x, v, t)), VLam _ t' ) ->
            convSkip x (instantiate t v) (instantiate t' v)
        (VLam _ (freshClosure -> (x, v, t)), VHLam _ t') ->
            convSkip x (instantiate t v) (t' v)
        (VLam _ (freshClosure -> (x, v, t)), t'        ) ->
            convSkip x (instantiate t v) (vApp t' v)
        (VHLam _ t, VLam _ (freshClosure -> (x, v, t'))) ->
            convSkip x (t v) (instantiate t' v)
        (VHLam _ t, VHLam _ t'                    ) ->
            let (x, v) = fresh "x" in convSkip x (t v) (t' v)
        (VHLam _ t, t'                            ) ->
            let (x, v) = fresh "x" in convSkip x (t v) (vApp t' v)
        (t, VLam _ (freshClosure -> (x, v, t'))) ->
            convSkip x (vApp t v) (instantiate t' v)
        (t, VHLam _ t'  ) ->
            let (x, v) = fresh "x" in convSkip x (vApp t v) (t' v)
        (VApp t u, VApp t' u') ->
            conv env t t' && conv env u u'
        (VPi a b, VPi a' (freshClosure -> (x, v, b'))) ->
            conv env a a' && convSkip x (instantiate b v) (instantiate b' v)
        (VPi a b, VHPi (fresh -> (x, v)) a' b') ->
            conv env a a' && convSkip x (instantiate b v) (b' v)
        (VHPi _ a b, VPi a' (freshClosure -> (x, v, b'))) ->
            conv env a a' && convSkip x (b v) (instantiate b' v)
        (VHPi _ a b, VHPi (fresh -> (x, v)) a' b') ->
            conv env a a' && convSkip x (b v) (b' v)
        (VBool, VBool) ->
            True
        (VBoolLit b, VBoolLit b') ->
            b == b'
        (VBoolAnd t u, VBoolAnd t' u') ->
            conv env t t' && conv env u u'
        (VBoolOr t u, VBoolOr t' u') ->
            conv env t t' && conv env u u'
        (VBoolEQ t u, VBoolEQ t' u') ->
            conv env t t' && conv env u u'
        (VBoolNE t u, VBoolNE t' u') ->
            conv env t t' && conv env u u'
        (VBoolIf t u v, VBoolIf t' u' v') ->
            conv env t t' && conv env u u' && conv env v v'
        (VBytes, VBytes) ->
            True
        (VBytesLit l, VBytesLit r) ->
            l == r
        (VNatural, VNatural) ->
            True
        (VNaturalLit n, VNaturalLit n') ->
            n == n'
        (VNaturalFold t _ u v, VNaturalFold t' _ u' v') ->
            conv env t t' && conv env u u' && conv env v v'
        (VNaturalBuild t, VNaturalBuild t') ->
            conv env t t'
        (VNaturalIsZero t, VNaturalIsZero t') ->
            conv env t t'
        (VNaturalEven t, VNaturalEven t') ->
            conv env t t'
        (VNaturalOdd t, VNaturalOdd t') ->
            conv env t t'
        (VNaturalToInteger t, VNaturalToInteger t') ->
            conv env t t'
        (VNaturalShow t, VNaturalShow t') ->
            conv env t t'
        (VNaturalSubtract x y, VNaturalSubtract x' y') ->
            conv env x x' && conv env y y'
        (VNaturalPlus t u, VNaturalPlus t' u') ->
            conv env t t' && conv env u u'
        (VNaturalTimes t u, VNaturalTimes t' u') ->
            conv env t t' && conv env u u'
        (VInteger, VInteger) ->
            True
        (VIntegerLit t, VIntegerLit t') ->
            t == t'
        (VIntegerClamp t, VIntegerClamp t') ->
            conv env t t'
        (VIntegerNegate t, VIntegerNegate t') ->
            conv env t t'
        (VIntegerShow t, VIntegerShow t') ->
            conv env t t'
        (VIntegerToDouble t, VIntegerToDouble t') ->
            conv env t t'
        (VDouble, VDouble) ->
            True
        (VDoubleLit n, VDoubleLit n') ->
            n == n'
        (VDoubleShow t, VDoubleShow t') ->
            conv env t t'
        (VText, VText) ->
            True
        (VTextLit cs, VTextLit cs') ->
            convChunks cs cs'
        (VTextAppend t u, VTextAppend t' u') ->
            conv env t t' && conv env u u'
        (VTextShow t, VTextShow t') ->
            conv env t t'
        (VTextReplace a b c, VTextReplace a' b' c') ->
            conv env a a' && conv env b b' && conv env c c'
        (VDate, VDate) ->
            True
        (VDateLiteral l, VDateLiteral r) ->
            l == r
        (VDateShow t, VDateShow t') ->
            conv env t t'
        (VTime, VTime) ->
            True
        (VTimeLiteral hhL mmL ssL fL pL, VTimeLiteral hhR mmR ssR fR pR) ->
            hhL == hhR && mmL == mmR && ssL == ssR && fL == fR && pL == pR
        (VTimeShow t, VTimeShow t') ->
            conv env t t'
        (VTimeZone, VTimeZone) ->
            True
        (VTimeZoneLiteral l, VTimeZoneLiteral r) ->
            l == r
        (VTimeZoneShow t, VTimeZoneShow t') ->
            conv env t t'
        (VList a, VList a') ->
            conv env a a'
        (VListLit _ xs, VListLit _ xs') ->
            eqListBy (conv env) (toList xs) (toList xs')
        (VListAppend t u, VListAppend t' u') ->
            conv env t t' && conv env u u'
        (VListBuild _ t, VListBuild _ t') ->
            conv env t t'
        (VListLength a t, VListLength a' t') ->
            conv env a a' && conv env t t'
        (VListHead _ t, VListHead _ t') ->
            conv env t t'
        (VListLast _ t, VListLast _ t') ->
            conv env t t'
        (VListIndexed _ t, VListIndexed _ t') ->
            conv env t t'
        (VListReverse _ t, VListReverse _ t') ->
            conv env t t'
        (VListFold a l _ t u, VListFold a' l' _ t' u') ->
            conv env a a' && conv env l l' && conv env t t' && conv env u u'
        (VOptional a, VOptional a') ->
            conv env a a'
        (VSome t, VSome t') ->
            conv env t t'
        (VNone _, VNone _) ->
            True
        (VRecord m, VRecord m') ->
            eqMapsBy (conv env) m m'
        (VRecordLit m, VRecordLit m') ->
            eqMapsBy (conv env) m m'
        (VUnion m, VUnion m') ->
            eqMapsBy (eqMaybeBy (conv env)) m m'
        (VCombine _ t u, VCombine _ t' u') ->
            conv env t t' && conv env u u'
        (VCombineTypes t u, VCombineTypes t' u') ->
            conv env t t' && conv env u u'
        (VPrefer t u, VPrefer t' u') ->
            conv env t t' && conv env u u'
        (VMerge t u _, VMerge t' u' _) ->
            conv env t t' && conv env u u'
        (VToMap t _, VToMap t' _) ->
            conv env t t'
        (VShowConstructor t, VShowConstructor t') ->
            conv env t t'
        (VField t k, VField t' k') ->
            conv env t t' && k == k'
        (VProject t (Left ks), VProject t' (Left ks')) ->
            conv env t t' && ks == ks'
        (VProject t (Right e), VProject t' (Right e')) ->
            conv env t t' && conv env e e'
        (VAssert t, VAssert t') ->
            conv env t t'
        (VEquivalent t u, VEquivalent t' u') ->
            conv env t t' && conv env u u'
        (VInject m k mt, VInject m' k' mt') ->
            eqMapsBy (eqMaybeBy (conv env)) m m' && k == k' && eqMaybeBy (conv env) mt mt'
        (VEmbed a, VEmbed a') ->
            a == a'
        (_, _) ->
            False
  where
    fresh :: Text -> (Text, Val a)
    fresh x = (x, VVar x (countEnvironment x env))
    {-# INLINE fresh #-}

    freshClosure :: Closure a -> (Text, Val a, Closure a)
    freshClosure closure@(Closure x _ _ _) = (x, snd (fresh x), closure)
    {-# INLINE freshClosure #-}

    convChunks :: VChunks a -> VChunks a -> Bool
    convChunks (VChunks xys z) (VChunks xys' z') =
      eqListBy (\(x, y) (x', y') -> x == x' && conv env y y') xys xys' && z == z'
    {-# INLINE convChunks #-}

    convSkip :: Text -> Val a -> Val a -> Bool
    convSkip x = conv (Skip env x)
    {-# INLINE convSkip #-}

judgmentallyEqual :: Eq a => Expr s a -> Expr t a -> Bool
judgmentallyEqual (Syntax.denote -> t) (Syntax.denote -> u) =
    conv Empty (eval Empty t) (eval Empty u)
{-# INLINABLE judgmentallyEqual #-}

data Names
  = EmptyNames
  | Bind !Names {-# UNPACK #-} !Text
  deriving Show

envNames :: Environment a -> Names
envNames Empty = EmptyNames
envNames (Imports _) = EmptyNames
envNames (Skip   env x  ) = Bind (envNames env) x
envNames (Extend env x _) = Bind (envNames env) x

-- | Resolve an 'Embed' by walking to 'Imports'.  'Empty' leaves it embedded,
--   which is what 'normalize' does for an import-free expression.
embedded :: Environment a -> a -> Val a
embedded (Imports resolve) a = resolve a
embedded (Skip env _) a = embedded env a
embedded (Extend env _ _) a = embedded env a
embedded Empty a = VEmbed a

countNames :: Text -> Names -> Int
countNames x = go 0
  where
    go !acc EmptyNames         = acc
    go  acc (Bind env x') = go (if x == x' then acc + 1 else acc) env

-- | How 'quoteMode' treats an iteration discovered while evaluating.
data QuoteMode
    = ExpandIters
    | CompactIters

-- | Quote a value into beta-normal form.
--
-- Iterations are expanded, so this is today's let-free normal form.
quote :: forall a. Eq a => Names -> Val a -> Expr Void a
quote = quoteMode ExpandIters

quoteMode :: forall a. Eq a => QuoteMode -> Names -> Val a -> Expr Void a
quoteMode mode !env !t0 =
    case t0 of
        VConst k ->
            Const k
        VVar !x !i ->
            Var (V x (countNames x env - i - 1))
        VApp t u ->
            quoteMode mode env t `qApp` u
        VLam a (freshClosure -> (x, v, t)) ->
            Lam
                mempty
                (Syntax.makeFunctionBinding x (quoteMode mode env a))
                (quoteBind x (instantiate t v))
        VHLam i t ->
            case i of
                Typed (fresh -> (x, v)) a ->
                    Lam mempty
                        (Syntax.makeFunctionBinding x (quoteMode mode env a))
                        (quoteBind x (t v))
                Prim ->
                    quoteMode mode env (t VPrimVar)
                NaturalSubtractZero ->
                    App NaturalSubtract (NaturalLit 0)
                TextReplaceEmpty ->
                    App TextReplace (TextLit (Chunks [] ""))
                TextReplaceEmptyArgument replacement ->
                    App (App TextReplace (TextLit (Chunks [] "")))
                        (quoteMode mode env replacement)

        VPi a (freshClosure -> (x, v, b)) ->
            Pi mempty x (quoteMode mode env a) (quoteBind x (instantiate b v))
        VHPi (fresh -> (x, v)) a b ->
            Pi mempty x (quoteMode mode env a) (quoteBind x (b v))
        VBool ->
            Bool
        VBoolLit b ->
            BoolLit b
        VBoolAnd t u ->
            BoolAnd (quoteMode mode env t) (quoteMode mode env u)
        VBoolOr t u ->
            BoolOr (quoteMode mode env t) (quoteMode mode env u)
        VBoolEQ t u ->
            BoolEQ (quoteMode mode env t) (quoteMode mode env u)
        VBoolNE t u ->
            BoolNE (quoteMode mode env t) (quoteMode mode env u)
        VBoolIf t u v ->
            BoolIf (quoteMode mode env t) (quoteMode mode env u) (quoteMode mode env v)
        VBytes ->
            Bytes
        VBytesLit b ->
            BytesLit b
        VNatural ->
            Natural
        VNaturalLit n ->
            NaturalLit n
        VNaturalFold a t u v ->
            NaturalFold `qApp` a `qApp` t `qApp` u `qApp` v
        VNaturalBuild t ->
            NaturalBuild `qApp` t
        VNaturalIsZero t ->
            NaturalIsZero `qApp` t
        VNaturalEven t ->
            NaturalEven `qApp` t
        VNaturalOdd t ->
            NaturalOdd `qApp` t
        VNaturalToInteger t ->
            NaturalToInteger `qApp` t
        VNaturalShow t ->
            NaturalShow `qApp` t
        VNaturalPlus t u ->
            NaturalPlus (quoteMode mode env t) (quoteMode mode env u)
        VNaturalTimes t u ->
            NaturalTimes (quoteMode mode env t) (quoteMode mode env u)
        VNaturalSubtract x y ->
            NaturalSubtract `qApp` x `qApp` y
        VInteger ->
            Integer
        VIntegerLit n ->
            IntegerLit n
        VIntegerClamp t ->
            IntegerClamp `qApp` t
        VIntegerNegate t ->
            IntegerNegate `qApp` t
        VIntegerShow t ->
            IntegerShow `qApp` t
        VIntegerToDouble t ->
            IntegerToDouble `qApp` t
        VDouble ->
            Double
        VDoubleLit n ->
            DoubleLit n
        VDoubleShow t ->
            DoubleShow `qApp` t
        VText ->
            Text
        VTextLit (VChunks xys z) ->
            TextLit (Chunks (fmap (fmap (quoteMode mode env)) xys) z)
        VTextAppend t u ->
            TextAppend (quoteMode mode env t) (quoteMode mode env u)
        VTextShow t ->
            TextShow `qApp` t
        VTextReplace a b c ->
            TextReplace `qApp` a `qApp` b `qApp` c
        VDate ->
            Date
        VDateLiteral d ->
            DateLiteral d
        VDateShow t ->
            DateShow `qApp` t
        VTime ->
            Time
        VTimeLiteral hh mm ss frac p ->
            TimeLiteral hh mm ss frac p
        VTimeShow t ->
            TimeShow `qApp` t
        VTimeZone ->
            TimeZone
        VTimeZoneLiteral z ->
            TimeZoneLiteral z
        VTimeZoneShow t ->
            TimeZoneShow `qApp` t
        VList t ->
            List `qApp` t
        VListLit ma ts ->
            ListLit (fmap (quoteMode mode env) ma) (fmap (quoteMode mode env) ts)
        VListAppend t u ->
            ListAppend (quoteMode mode env t) (quoteMode mode env u)
        VListBuild a t ->
            ListBuild `qApp` a `qApp` t
        VListFold a l t u v ->
            ListFold `qApp` a `qApp` l `qApp` t `qApp` u `qApp` v
        VListLength a t ->
            ListLength `qApp` a `qApp` t
        VListHead a t ->
            ListHead `qApp` a `qApp` t
        VListLast a t ->
            ListLast `qApp` a `qApp` t
        VListIndexed a t ->
            ListIndexed `qApp` a `qApp` t
        VListReverse a t ->
            ListReverse `qApp` a `qApp` t
        VOptional a ->
            Optional `qApp` a
        VSome t ->
            Some (quoteMode mode env t)
        VNone t ->
            None `qApp` t
        VRecord m ->
            Record (fmap quoteRecordField m)
        VRecordLit m ->
            RecordLit (fmap quoteRecordField m)
        VUnion m ->
            Union (fmap (fmap (quoteMode mode env)) m)
        VCombine mk t u ->
            Combine mempty mk (quoteMode mode env t) (quoteMode mode env u)
        VCombineTypes t u ->
            CombineTypes mempty (quoteMode mode env t) (quoteMode mode env u)
        VPrefer t u ->
            Prefer mempty PreferFromSource (quoteMode mode env t) (quoteMode mode env u)
        VMerge t u ma ->
            Merge (quoteMode mode env t) (quoteMode mode env u) (fmap (quoteMode mode env) ma)
        VToMap t ma ->
            ToMap (quoteMode mode env t) (fmap (quoteMode mode env) ma)
        VShowConstructor t ->
            ShowConstructor (quoteMode mode env t)
        VField t k ->
            Field (quoteMode mode env t) $ Syntax.makeFieldSelection k
        VProject t p ->
            Project (quoteMode mode env t) (first Dhall.Set.toList (fmap (quoteMode mode env) p))
        VAssert t ->
            Assert (quoteMode mode env t)
        VEquivalent t u ->
            Equivalent mempty (quoteMode mode env t) (quoteMode mode env u)
        VWith e ks v ->
            With (quoteMode mode env e) ks (quoteMode mode env v)
        VInject m k Nothing ->
            Field (Union (fmap (fmap (quoteMode mode env)) m)) $ Syntax.makeFieldSelection k
        VInject m k (Just t) ->
            Field (Union (fmap (fmap (quoteMode mode env)) m)) (Syntax.makeFieldSelection k) `qApp` t
        VIter n f s ->
            quoteIter mode env n f s
        VEmbed a ->
            Embed a
        VPrimVar ->
            error errorMsg
  where
    fresh :: Text -> (Text, Val a)
    fresh x = (x, VVar x (countNames x env))
    {-# INLINE fresh #-}

    freshClosure :: Closure a -> (Text, Val a, Closure a)
    freshClosure closure@(Closure x _ _ _) = (x, snd (fresh x), closure)
    {-# INLINE freshClosure #-}

    quoteBind :: Text -> Val a -> Expr Void a
    quoteBind x = quoteMode mode (Bind env x)
    {-# INLINE quoteBind #-}

    qApp :: Expr Void a -> Val a -> Expr Void a
    qApp t VPrimVar = t
    qApp t u        = App t (quoteMode mode env u)
    {-# INLINE qApp #-}

    quoteRecordField :: Val a -> RecordField Void a
    quoteRecordField = Syntax.makeRecordField . quoteMode mode env
    {-# INLINE quoteRecordField #-}

-- | Quote a value, stopping after about @budget@ bytes of rendered text.
--
--   This is a different function from 'quote'.  @--max-output-size@ passes its
--   byte count here.  The count is not a syntax-node count: each node spends
--   a few bytes of syntax plus the length of any name or literal it prints.
--   A long text literal therefore spends many bytes in one node, and quoting
--   stops once the estimate reaches @budget@.  'Dhall.Bounded.prettyBounded'
--   still cuts the real rendering at that same count, because layout
--   (indentation and line breaks) is not known yet.
--
--   Returns the expression and whether it was cut short.  A cut-off expression
--   ends in @\"…\"@ and does not force the parts that were not quoted: lambda
--   bodies, the tail of a list, later record fields, and the payload of
--   @Some@.  Strict fields are already evaluated; this only limits how much
--   of them is turned into syntax.
--
--   A budget that cannot pay for one node yields the truncation marker.
quoteBounded
    :: forall a. Eq a => Int -> Names -> Val a -> (Expr Void a, Bool)
quoteBounded budget env0 val0 =
    State.evalState (go env0 val0) budget
  where
    -- Punctuation, spaces, and a typical bit of indentation.  Payload length
    -- is charged separately, so this is not a guess at the size of a literal.
    syntacticBytes :: Int
    syntacticBytes = 4

    marker :: Expr Void a
    marker = TextLit (Chunks [] "…")

    -- | Pay @cost@ bytes.  'False' means this node does not fit and must not
    --   be forced.
    charge :: Int -> State.State Int Bool
    charge cost = do
        left <- State.get
        if left <= 0 || cost > left
            then return False
            else do
                State.put (left - cost)
                return True

    go :: Names -> Val a -> State.State Int (Expr Void a, Bool)
    go env val = do
        paid <- charge syntacticBytes
        if not paid
            then return (marker, True)
            else step env val

    child :: Names -> Val a -> State.State Int (Expr Void a, Bool)
    child = go

    both
        :: Names
        -> Val a
        -> Val a
        -> (Expr Void a -> Expr Void a -> Expr Void a)
        -> State.State Int (Expr Void a, Bool)
    both env t u k = do
        (t', cutT) <- child env t
        if cutT
            then return (k t' marker, True)
            else do
                (u', cutU) <- child env u
                return (k t' u', cutU)

    one :: Names -> Val a -> (Expr Void a -> Expr Void a) -> State.State Int (Expr Void a, Bool)
    one env t k = do
        (t', cut) <- child env t
        return (k t', cut)

    qAppE :: Names -> Expr Void a -> Val a -> State.State Int (Expr Void a, Bool)
    qAppE _ t VPrimVar = return (t, False)
    qAppE env t u = do
        (u', cut) <- child env u
        return (App t u', cut)

    apps :: Names -> Expr Void a -> [Val a] -> State.State Int (Expr Void a, Bool)
    apps _ t [] = return (t, False)
    apps env t (u : us) = do
        (t', cut) <- qAppE env t u
        if cut
            then return (t', True)
            else do
                (t'', cut') <- apps env t' us
                return (t'', cut')

    quoteSeq :: Names -> Seq (Val a) -> State.State Int (Seq (Expr Void a), Bool)
    quoteSeq env ts = case Sequence.viewl ts of
        EmptyL -> return (Sequence.empty, False)
        x :< xs -> do
            left <- State.get
            if left <= 0
                then return (Sequence.singleton marker, True)
                else do
                    (x', cut) <- child env x
                    if cut
                        then return (Sequence.singleton x', True)
                        else do
                            (xs', cut') <- quoteSeq env xs
                            return (x' Sequence.<| xs', cut')

    freshName :: Names -> Text -> (Text, Val a)
    freshName env x = (x, VVar x (countNames x env))

    step :: Names -> Val a -> State.State Int (Expr Void a, Bool)
    step env val = case val of
        VConst k -> return (Const k, False)
        VVar x i -> do
            paid <- charge (Text.length x)
            if paid
                then return (Var (V x (countNames x env - i - 1)), False)
                else return (marker, True)
        VPrimVar -> return (marker, True)
        VApp t u -> do
            (t', cut) <- child env t
            if cut then return (t', True) else qAppE env t' u
        VLam a closure@(Closure x _ _ _) -> do
            (a', cut) <- child env a
            if cut
                then return (Lam mempty (Syntax.makeFunctionBinding x a') marker, True)
                else do
                    let v = snd (freshName env x)
                    (b', cut') <- child (Bind env x) (instantiate closure v)
                    return (Lam mempty (Syntax.makeFunctionBinding x a') b', cut')
        VHLam i t -> case i of
            Typed x a -> do
                (a', cut) <- child env a
                if cut
                    then return (Lam mempty (Syntax.makeFunctionBinding x a') marker, True)
                    else do
                        let v = snd (freshName env x)
                        (b', cut') <- child (Bind env x) (t v)
                        return (Lam mempty (Syntax.makeFunctionBinding x a') b', cut')
            Prim -> child env (t VPrimVar)
            NaturalSubtractZero ->
                return (App NaturalSubtract (NaturalLit 0), False)
            TextReplaceEmpty ->
                return (App TextReplace (TextLit (Chunks [] "")), False)
            TextReplaceEmptyArgument replacement ->
                qAppE env (App TextReplace (TextLit (Chunks [] ""))) replacement
        VPi a closure@(Closure x _ _ _) -> do
            (a', cut) <- child env a
            if cut
                then return (Pi mempty x a' marker, True)
                else do
                    let v = snd (freshName env x)
                    (b', cut') <- child (Bind env x) (instantiate closure v)
                    return (Pi mempty x a' b', cut')
        VHPi x a b -> do
            (a', cut) <- child env a
            if cut
                then return (Pi mempty x a' marker, True)
                else do
                    let v = snd (freshName env x)
                    (b', cut') <- child (Bind env x) (b v)
                    return (Pi mempty x a' b', cut')
        VBool -> return (Bool, False)
        VBoolLit b -> return (BoolLit b, False)
        VBoolAnd t u -> both env t u BoolAnd
        VBoolOr t u -> both env t u BoolOr
        VBoolEQ t u -> both env t u BoolEQ
        VBoolNE t u -> both env t u BoolNE
        VBoolIf t u v -> do
            (t', c1) <- child env t
            (u', c2) <- child env u
            (v', c3) <- child env v
            return (BoolIf t' u' v', c1 || c2 || c3)
        VBytes -> return (Bytes, False)
        VBytesLit b -> return (BytesLit b, False)
        VNatural -> return (Natural, False)
        VNaturalLit n -> do
            paid <- charge (decimalDigits (fromIntegral n :: Integer))
            if paid
                then return (NaturalLit n, False)
                else return (marker, True)
        VNaturalFold a t u v -> apps env NaturalFold [a, t, u, v]
        VNaturalBuild t -> apps env NaturalBuild [t]
        VNaturalIsZero t -> apps env NaturalIsZero [t]
        VNaturalEven t -> apps env NaturalEven [t]
        VNaturalOdd t -> apps env NaturalOdd [t]
        VNaturalToInteger t -> apps env NaturalToInteger [t]
        VNaturalShow t -> apps env NaturalShow [t]
        VNaturalSubtract x y -> apps env NaturalSubtract [x, y]
        VNaturalPlus t u -> both env t u NaturalPlus
        VNaturalTimes t u -> both env t u NaturalTimes
        VInteger -> return (Integer, False)
        VIntegerLit n -> do
            paid <- charge (decimalDigits n)
            if paid
                then return (IntegerLit n, False)
                else return (marker, True)
        VIntegerClamp t -> apps env IntegerClamp [t]
        VIntegerNegate t -> apps env IntegerNegate [t]
        VIntegerShow t -> apps env IntegerShow [t]
        VIntegerToDouble t -> apps env IntegerToDouble [t]
        VDouble -> return (Double, False)
        VDoubleLit n -> return (DoubleLit n, False)
        VDoubleShow t -> apps env DoubleShow [t]
        VText -> return (Text, False)
        VTextLit (VChunks xys z) -> do
            let payload =
                    2 + Text.length z + sum [ Text.length txt | (txt, _) <- xys ]
            paid <- charge payload
            if not paid
                then return (marker, True)
                else do
                    (pieces, cut) <- quoteChunks env xys
                    return (TextLit (Chunks pieces z), cut)
        VTextAppend t u -> both env t u TextAppend
        VTextShow t -> apps env TextShow [t]
        VTextReplace a b c -> apps env TextReplace [a, b, c]
        VDate -> return (Date, False)
        VDateLiteral d -> return (DateLiteral d, False)
        VDateShow t -> apps env DateShow [t]
        VTime -> return (Time, False)
        VTimeLiteral hh mm ss frac p -> return (TimeLiteral hh mm ss frac p, False)
        VTimeShow t -> apps env TimeShow [t]
        VTimeZone -> return (TimeZone, False)
        VTimeZoneLiteral z -> return (TimeZoneLiteral z, False)
        VTimeZoneShow t -> apps env TimeZoneShow [t]
        VList t -> apps env List [t]
        VListLit ma ts -> do
            (ma', cutA) <- case ma of
                Nothing -> return (Nothing, False)
                Just a -> do
                    (a', c) <- child env a
                    return (Just a', c)
            (ts', cutS) <- quoteSeq env ts
            return (ListLit ma' ts', cutA || cutS)
        VListAppend t u -> both env t u ListAppend
        VListBuild a t -> apps env ListBuild [a, t]
        VListFold a l t u v -> apps env ListFold [a, l, t, u, v]
        VListLength a t -> apps env ListLength [a, t]
        VListHead a t -> apps env ListHead [a, t]
        VListLast a t -> apps env ListLast [a, t]
        VListIndexed a t -> apps env ListIndexed [a, t]
        VListReverse a t -> apps env ListReverse [a, t]
        VOptional a -> apps env Optional [a]
        VSome t -> one env t Some
        VNone t -> apps env None [t]
        VRecord m -> do
            (m', cut) <- quoteMap env m
            return (Record m', cut)
        VRecordLit m -> do
            (m', cut) <- quoteMap env m
            return (RecordLit m', cut)
        VUnion m -> do
            (m', cut) <- quoteMaybeMap env m
            return (Union m', cut)
        VCombine mk t u -> do
            (t', c1) <- child env t
            (u', c2) <- child env u
            return (Combine mempty mk t' u', c1 || c2)
        VCombineTypes t u -> do
            (t', c1) <- child env t
            (u', c2) <- child env u
            return (CombineTypes mempty t' u', c1 || c2)
        VPrefer t u -> do
            (t', c1) <- child env t
            (u', c2) <- child env u
            return (Prefer mempty PreferFromSource t' u', c1 || c2)
        VMerge t u ma -> do
            (t', c1) <- child env t
            (u', c2) <- child env u
            (ma', c3) <- case ma of
                Nothing -> return (Nothing, False)
                Just a -> do
                    (a', c) <- child env a
                    return (Just a', c)
            return (Merge t' u' ma', c1 || c2 || c3)
        VToMap t ma -> do
            (t', c1) <- child env t
            (ma', c2) <- case ma of
                Nothing -> return (Nothing, False)
                Just a -> do
                    (a', c) <- child env a
                    return (Just a', c)
            return (ToMap t' ma', c1 || c2)
        VShowConstructor t -> one env t ShowConstructor
        VField t k -> one env t (\e -> Field e (Syntax.makeFieldSelection k))
        VInject m k Nothing -> do
            (m', cut) <- quoteMaybeMap env m
            return (Field (Union m') (Syntax.makeFieldSelection k), cut)
        VInject m k (Just t) -> do
            (m', cut) <- quoteMaybeMap env m
            if cut
                then return (Field (Union m') (Syntax.makeFieldSelection k), True)
                else qAppE env (Field (Union m') (Syntax.makeFieldSelection k)) t
        VProject t p -> do
            (t', c1) <- child env t
            case p of
                Left s -> return (Project t' (Left (Dhall.Set.toList s)), c1)
                Right u -> do
                    (u', c2) <- child env u
                    return (Project t' (Right u'), c1 || c2)
        VAssert t -> one env t Assert
        VEquivalent t u -> do
            (t', c1) <- child env t
            (u', c2) <- child env u
            return (Equivalent mempty t' u', c1 || c2)
        VWith e ks v -> do
            (e', c1) <- child env e
            (v', c2) <- child env v
            return (With e' ks v', c1 || c2)
        VIter n f s
            | n > 4 -> return (marker, True)
            | otherwise -> go env (expandIter n f s)
        VEmbed a -> return (Embed a, False)

    quoteChunks _ [] = return ([], False)
    quoteChunks env ((txt, bit) : rest) = do
        (e, cut) <- child env bit
        if cut
            then return ([(txt, e)], True)
            else do
                (rest', cut') <- quoteChunks env rest
                return ((txt, e) : rest', cut')

    -- A record field prints at least the label and a separator.
    fieldCost k = Text.length k + 4

    quoteMap env m = goPairs [] (Map.toList m)
      where
        goPairs acc [] = return (Map.fromList (reverse acc), False)
        goPairs acc ((k, v) : rest) = do
            paid <- charge (fieldCost k)
            if not paid
                then return (Map.fromList (reverse acc), True)
                else do
                    (e, cut) <- child env v
                    let acc' = (k, Syntax.makeRecordField e) : acc
                    if cut
                        then return (Map.fromList (reverse acc'), True)
                        else goPairs acc' rest

    quoteMaybeMap env m = goPairs [] (Map.toList m)
      where
        goPairs acc [] = return (Map.fromList (reverse acc), False)
        goPairs acc ((k, mv) : rest) = do
            paid <- charge (fieldCost k)
            if not paid
                then return (Map.fromList (reverse acc), True)
                else case mv of
                    Nothing -> goPairs ((k, Nothing) : acc) rest
                    Just v -> do
                        (e, cut) <- child env v
                        let acc' = (k, Just e) : acc
                        if cut
                            then return (Map.fromList (reverse acc'), True)
                            else goPairs acc' rest

decimalDigits :: Integer -> Int
decimalDigits n
    | n < 0 = 1 + decimalDigits (-n)
    | n < 10 = 1
    | otherwise = 1 + decimalDigits (n `div` 10)

-- | Quote a value as an NFLB term.
--
-- An iteration whose unshared expansion exceeds the compact threshold stays
-- one frame plus a spine, including several holes. A smaller iteration is
-- expanded so Share sees the real term. Small terms then go through Share
-- and Factor, matching the oracle. Large terms are shared and not searched.
-- 'quote' itself stays in the expanding mode so closure classification can
-- still read a body.
quoteNFLB :: Eq a => Names -> Val a -> Expr t a
quoteNFLB names val =
    -- Share places the lets it creates. A compact iteration is already one
    -- frame, so its closed lets sit where the iterator was; lift those out
    -- to the binder that captures them.
    --
    -- Factor's decomposition search is only for a small quoted term, so a
    -- hand-expanded catalog tower still matches the oracle. A large term is
    -- shared and not searched; its iterations must already be 'VIter'.
    let quoted = quoteMode CompactIters names val
        shared
            | exprSize quoted <= factorNodeLimit = NFLB.shareFactor quoted
            | otherwise = NFLB.share quoted
    in  NFLB.floatClosed shared
{-# NOINLINE quoteNFLB #-}

-- | Quoted terms at or below this size still run Factor. Above it, Factor's
-- search over every subterm dominates normalization of records and lists.
factorNodeLimit :: Int
factorNodeLimit = 512

-- | Quote the compact normal form, then drop any tail that does not fit in
--   @budget@ estimated bytes.
--
--   The estimate matches 'quoteBounded': a few bytes of syntax per node, plus
--   the length of names and literals.  A compact term that fits is returned
--   unchanged, and the 'Bool' is 'False'.  A term that does not fit is cut
--   down to a prefix (the leading fields of a record, the leading elements of
--   a list, the start of an application) and the 'Bool' is 'True'.  The cut
--   is the text literal @"…"@.  Shared structure is not copied out to fill
--   the budget: the trim walks the compact term, not the expanded one.
quoteCapped :: Eq a => Int -> Names -> Val a -> (Expr Void a, Bool)
quoteCapped budget env val = trimExpr budget (quoteNFLB env val)

-- | Keep a prefix of @expr@ whose estimated rendering fits in @budget@ bytes.
trimExpr :: Int -> Expr s a -> (Expr s a, Bool)
trimExpr budget expr0
    | budget <= 0 = (trimMarker, True)
    | otherwise = State.evalState (go expr0) budget
  where
    trimMarker :: Expr s a
    trimMarker = TextLit (Chunks [] "…")

    syntacticBytes :: Int
    syntacticBytes = 4

    charge :: Int -> State.State Int Bool
    charge cost = do
        left <- State.get
        if left <= 0 || cost > left
            then return False
            else do
                State.put (left - cost)
                return True

    go :: Expr s a -> State.State Int (Expr s a, Bool)
    go e = do
        left <- State.get
        let cost = estimate e
        if left > 0 && cost <= left
            then do
                State.put (left - cost)
                return (e, False)
            else trim e

    trim :: Expr s a -> State.State Int (Expr s a, Bool)
    trim e = case Syntax.shallowDenote e of
        RecordLit m -> trimFields RecordLit m
        Record m -> trimFields Record m
        Union m -> trimUnion m
        ListLit t xs -> trimList t xs
        App f a -> trimApp f a
        Let b body -> trimLet b body
        _ -> return (trimMarker, True)

    trimFields k m = do
        paid <- charge syntacticBytes
        if not paid
            then return (trimMarker, True)
            else goFields [] (Map.toList m)
      where
        goFields acc [] =
            return (k (Map.fromList (reverse acc)), False)
        goFields acc ((name, field) : rest) = do
            paid <- charge (Text.length name + 4)
            if not paid
                then return (k (Map.fromList (reverse acc)), True)
                else do
                    (v, cut) <- go (Syntax.recordFieldValue field)
                    let acc' = (name, Syntax.makeRecordField v) : acc
                    if cut
                        then return (k (Map.fromList (reverse acc')), True)
                        else goFields acc' rest

    trimUnion m = do
        paid <- charge syntacticBytes
        if not paid
            then return (trimMarker, True)
            else goAlts [] (Map.toList m)
      where
        goAlts acc [] =
            return (Union (Map.fromList (reverse acc)), False)
        goAlts acc ((name, mv) : rest) = do
            paid <- charge (Text.length name + 4)
            if not paid
                then return (Union (Map.fromList (reverse acc)), True)
                else case mv of
                    Nothing -> goAlts ((name, Nothing) : acc) rest
                    Just v -> do
                        (v', cut) <- go v
                        let acc' = (name, Just v') : acc
                        if cut
                            then return (Union (Map.fromList (reverse acc')), True)
                            else goAlts acc' rest

    trimList t xs = do
        paid <- charge syntacticBytes
        if not paid
            then return (trimMarker, True)
            else do
                (t', cutT) <- case t of
                    Nothing -> return (Nothing, False)
                    Just a -> do
                        (a', c) <- go a
                        return (Just a', c)
                if cutT
                    then return (ListLit t' Sequence.empty, True)
                    else do
                        (xs', cut) <- goSeq [] (toList xs)
                        return (ListLit t' (Sequence.fromList (reverse xs')), cut)

    goSeq acc [] = return (acc, False)
    goSeq acc (x : xs) = do
        (x', cut) <- go x
        if cut
            then return (x' : acc, True)
            else goSeq (x' : acc) xs

    trimApp f a = do
        paid <- charge syntacticBytes
        if not paid
            then return (trimMarker, True)
            else do
                (f', cutF) <- go f
                if cutF
                    then return (f', True)
                    else do
                        (a', cutA) <- go a
                        return (App f' a', cutA)

    trimLet b body = do
        paid <- charge (Text.length (Syntax.variable b) + syntacticBytes)
        if not paid
            then return (trimMarker, True)
            else do
                (rhs, cutR) <- go (Syntax.value b)
                let binding = Syntax.makeBinding (Syntax.variable b) rhs
                if cutR
                    then return (Let binding trimMarker, True)
                    else do
                        annCut <- case Syntax.annotation b of
                            Nothing -> return (binding, False)
                            Just (_, ann) -> do
                                (ann', c) <- go ann
                                return
                                    ( binding
                                        { Syntax.annotation = Just (Nothing, ann')
                                        }
                                    , c
                                    )
                        let (binding', cutA) = annCut
                        if cutA
                            then return (Let binding' trimMarker, True)
                            else do
                                (body', cutB) <- go body
                                return (Let binding' body', cutB)

-- | Estimated rendered size, using the same charges as 'quoteBounded'.
estimate :: Expr s a -> Int
estimate e = case Syntax.shallowDenote e of
    Var (V n _) -> syntacticBytes + Text.length n
    NaturalLit n -> syntacticBytes + decimalDigits (fromIntegral n :: Integer)
    IntegerLit n -> syntacticBytes + decimalDigits n
    TextLit (Chunks xs t) ->
        syntacticBytes + 2 + Text.length t
            + sum [ Text.length txt + estimate bit | (txt, bit) <- xs ]
    RecordLit m -> fields m
    Record m -> fields m
    Union m ->
        syntacticBytes
            + sum
                [ Text.length k + 4 + maybe 0 estimate v
                | (k, v) <- Map.toList m
                ]
    ListLit ma xs ->
        syntacticBytes + maybe 0 estimate ma + sum (fmap estimate xs)
    App f a -> syntacticBytes + estimate f + estimate a
    Lam _ fb b ->
        syntacticBytes
            + Text.length (Syntax.functionBindingVariable fb)
            + estimate (Syntax.functionBindingAnnotation fb)
            + estimate b
    Pi _ x a b -> syntacticBytes + Text.length x + estimate a + estimate b
    Let b body ->
        syntacticBytes
            + Text.length (Syntax.variable b)
            + estimate (Syntax.value b)
            + maybe 0 (estimate . snd) (Syntax.annotation b)
            + estimate body
    _ ->
        syntacticBytes + sum (map estimate (toListOf Syntax.subExpressions e))
  where
    syntacticBytes = 4

    fields m =
        syntacticBytes
            + sum
                [ Text.length k + 4 + estimate (Syntax.recordFieldValue v)
                | (k, v) <- Map.toList m
                ]

-- | Normalize an expression in an environment of values. Any variable pointing out of
--   the environment is treated as opaque free variable.
nf :: Eq a => Environment a -> Expr s a -> Expr t a
nf !env = quoteNFLB (envNames env) . eval env . Syntax.denote

normalize :: Eq a => Expr s a -> Expr t a
normalize = nf Empty
{-# INLINABLE normalize #-}

-- | β-normal form with every @let@ substituted. The NFLB oracle expands this
-- for catalog-sized terms. Production code uses 'normalize'.
normalizeBeta :: Eq a => Expr s a -> Expr t a
normalizeBeta = Syntax.renote . quote EmptyNames . eval Empty . Syntax.denote

-- | Normal form with let-bindings. This is 'normalize'.
normalizeNFLB :: Eq a => Expr s a -> Expr t a
normalizeNFLB = normalize

-- | Reference Share/Factor expander. Test oracle for catalog-sized terms.
nflbOracle :: Eq a => Expr s a -> Expr t a
nflbOracle = NFLB.shareFactor

-- | Fast single-hole iteration. @n@ is the number of applications of @lam@.
nflbFastIter :: Eq a => Int -> Expr s a -> Expr s a -> Expr t a
nflbFastIter = NFLB.fastIter

-- | Float closed @let@s out to the binder that actually captures them.
nflbFloat :: Expr s a -> Expr t a
nflbFloat = NFLB.floatClosed

quoteIter :: Eq a => QuoteMode -> Names -> Int -> Val a -> Val a -> Expr Void a
quoteIter mode env n f s
    | CompactIters <- mode
    , n >= 2
    , VLam _ (Closure x _ body _) <- f
    , let holes = countFree x 0 body
    , holes >= 1
    , let qlam = quoteMode mode env f
          qseed = quoteMode mode env s
          -- The stored body only names lets that quoting unfolds. Weigh
          -- that quoted frame, or a small-looking closure expands into
          -- the tower Share would then have to search.
          frameSize = max (exprSize body) (exprSize qlam)
    , expandedBound holes frameSize n > threshold
        || fromIntegral (exprSize qseed) > threshold
    , Just e <- NFLB.fastIterCompact n qlam qseed
    = e
    | otherwise = quoteMode mode env (expandIter n f s)
  where
    threshold = fromIntegral compactIterThreshold :: Integer

-- | Unshared ink of a multi-hole tower, capped once it passes the threshold.
--
-- One hole is linear in the frame, so a small tower still expands and Share
-- sees the real term. Several holes grow as @holes ^ n@; past the threshold
-- the factored let is emitted and the substituted tower is not built.
expandedBound :: Int -> Int -> Int -> Integer
expandedBound holes frameSize n =
    let h = fromIntegral (max 1 holes) :: Integer
        f = fromIntegral (max 1 frameSize) :: Integer
        limit = fromIntegral compactIterThreshold :: Integer
        go 0 acc = acc
        go k acc
            | acc > limit = acc
            | otherwise = go (k - 1) (f - h + h * acc)
    in  go n 1

-- | Unshared expansion ink above which a multi-hole iteration is kept as a
--   frame and a spine. Smaller towers are expanded so Share can match the
--   oracle, including identical filled frames.
compactIterThreshold :: Int
compactIterThreshold = 8000

exprSize :: Expr s a -> Int
exprSize e = 1 + sum (map exprSize (toListOf Syntax.subExpressions e))

countFree :: Text -> Int -> Expr s a -> Int
countFree name i = \case
    Var (V y j) -> if y == name && j == i then 1 else 0
    Lam _ fb b ->
        countFree name i (functionBindingAnnotation fb)
            + countFree
                name
                (if functionBindingVariable fb == name then i + 1 else i)
                b
    Pi _ x a b ->
        countFree name i a
            + countFree name (if x == name then i + 1 else i) b
    Let b body ->
        countFree name i (value b)
            + maybe 0 (countFree name i . snd) (annotation b)
            + countFree name (if variable b == name then i + 1 else i) body
    e -> sum (map (countFree name i) (toListOf Syntax.subExpressions e))

alphaNormalize :: Expr s a -> Expr s a
alphaNormalize = goEnv EmptyNames
  where
    goVar :: Names -> Text -> Int -> Expr s a
    goVar e topX topI = go 0 e topI
      where
        go !acc (Bind env x) !i
          | x == topX = if i == 0 then Var (V "_" acc) else go (acc + 1) env (i - 1)
          | otherwise = go (acc + 1) env i
        go _ EmptyNames i = Var (V topX i)

    goEnv :: Names -> Expr s a -> Expr s a
    goEnv !e0 t0 =
        case t0 of
            Const k ->
                Const k
            Var (V x i) ->
                goVar e0 x i
            Lam cs (FunctionBinding src0 x src1 src2 t) u ->
                Lam cs (FunctionBinding src0 "_" src1 src2 (go t)) (goBind x u)
            Pi cs x a b ->
                Pi cs "_" (go a) (goBind x b)
            App t u ->
                App (go t) (go u)
            Let (Binding src0 x src1 mA src2 a) b ->
                Let (Binding src0 "_" src1 (fmap (fmap go) mA) src2 (go a)) (goBind x b)
            Annot t u ->
                Annot (go t) (go u)
            Bool ->
                Bool
            BoolLit b ->
                BoolLit b
            BoolAnd t u ->
                BoolAnd (go t) (go u)
            BoolOr t u ->
                BoolOr  (go t) (go u)
            BoolEQ t u ->
                BoolEQ  (go t) (go u)
            BoolNE t u ->
                BoolNE  (go t) (go u)
            BoolIf b t f ->
                BoolIf  (go b) (go t) (go f)
            Bytes ->
                Bytes
            BytesLit b ->
                BytesLit b
            Natural ->
                Natural
            NaturalLit n ->
                NaturalLit n
            NaturalFold ->
                NaturalFold
            NaturalBuild ->
                NaturalBuild
            NaturalIsZero ->
                NaturalIsZero
            NaturalEven ->
                NaturalEven
            NaturalOdd ->
                NaturalOdd
            NaturalToInteger ->
                NaturalToInteger
            NaturalShow ->
                NaturalShow
            NaturalSubtract ->
                NaturalSubtract
            NaturalPlus t u ->
                NaturalPlus (go t) (go u)
            NaturalTimes t u ->
                NaturalTimes (go t) (go u)
            Integer ->
                Integer
            IntegerLit n ->
                IntegerLit n
            IntegerClamp ->
                IntegerClamp
            IntegerNegate ->
                IntegerNegate
            IntegerShow ->
                IntegerShow
            IntegerToDouble ->
                IntegerToDouble
            Double ->
                Double
            DoubleLit n ->
                DoubleLit n
            DoubleShow ->
                DoubleShow
            Text ->
                Text
            TextLit cs ->
                TextLit (goChunks cs)
            TextAppend t u ->
                TextAppend (go t) (go u)
            TextShow ->
                TextShow
            TextReplace ->
                TextReplace
            Date ->
                Date
            DateLiteral d ->
                DateLiteral d
            DateShow ->
                DateShow
            Time ->
                Time
            TimeLiteral hh mm ss frac p ->
                TimeLiteral hh mm ss frac p
            TimeShow ->
                TimeShow
            TimeZone ->
                TimeZone
            TimeZoneLiteral z ->
                TimeZoneLiteral z
            TimeZoneShow ->
                TimeZoneShow
            List ->
                List
            ListLit ma ts ->
                ListLit (fmap go ma) (fmap go ts)
            ListAppend t u ->
                ListAppend (go t) (go u)
            ListBuild ->
                ListBuild
            ListFold ->
                ListFold
            ListLength ->
                ListLength
            ListHead ->
                ListHead
            ListLast ->
                ListLast
            ListIndexed ->
                ListIndexed
            ListReverse ->
                ListReverse
            Optional ->
                Optional
            Some t ->
                Some (go t)
            None ->
                None
            Record kts ->
                Record (goRecordField <$> kts)
            RecordLit kts ->
                RecordLit (goRecordField <$> kts)
            Union kts ->
                Union (fmap (fmap go) kts)
            Combine cs m t u ->
                Combine cs m (go t) (go u)
            CombineTypes cs t u ->
                CombineTypes cs (go t) (go u)
            Prefer cs b t u ->
                Prefer cs b (go t) (go u)
            RecordCompletion t u ->
                RecordCompletion (go t) (go u)
            Merge x y ma ->
                Merge (go x) (go y) (fmap go ma)
            ToMap x ma ->
                ToMap (go x) (fmap go ma)
            ShowConstructor x ->
                ShowConstructor (go x)
            Field t k ->
                Field (go t) k
            Project t ks ->
                Project (go t) (fmap go ks)
            Assert t ->
                Assert (go t)
            Equivalent cs t u ->
                Equivalent cs (go t) (go u)
            With e k v ->
                With (go e) k (go v)
            Note s e ->
                Note s (go e)
            ImportAlt t u ->
                ImportAlt (go t) (go u)
            Embed a ->
                Embed a
      where
        go                     = goEnv e0
        goBind x               = goEnv (Bind e0 x)
        goChunks (Chunks ts x) = Chunks (fmap (fmap go) ts) x
        goRecordField (RecordField s0 e s1 s2) = RecordField s0 (go e) s1 s2
