{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}

{-# OPTIONS_GHC -Wall #-}

-- | Encode the αβ-normal form of a resolved expression as CBOR without
-- building the intermediate normal-form 'Expr'.
--
-- The bytes match @'Dhall.Binary.encodeExpression' . 'Dhall.Core.alphaNormalize'
-- . 'Dhall.Core.normalize'@.  Evaluation still computes the normal form as
-- a 'Val'; only quoting and α-renaming are fused into the encoder.
module Dhall.Binary.NormalForm
    ( encodeNormalForm
    , encodeNormalFormLazy
    ) where

import Codec.CBOR.Encoding (Encoding)
import Data.ByteString (ByteString)
import Data.String (fromString)
import Data.Text (Text)
import Data.Void (Void, absurd)
import Data.Word (Word8)
import Dhall.Eval
    ( Closure (..)
    , Environment (..)
    , HLamInfo (..)
    , Names (..)
    , Val (..)
    , VChunks (..)
    , countNames
    , envNames
    , eval
    , instantiate
    )
import Dhall.Syntax
    ( Const (..)
    , DhallDouble (..)
    , Expr
    , WithComponent (..)
    )
import GHC.Float (double2Float, float2Double)
import Numeric.Half (fromHalf, toHalf)
import Prelude hiding (exponent)

import qualified Codec.CBOR.Encoding as Encoding
import qualified Codec.CBOR.Write as Write
import qualified Data.ByteString.Lazy as Lazy
import qualified Data.Foldable as Foldable
import qualified Data.Sequence as Sequence
import qualified Data.Time as Time
import qualified Dhall.Map as Map
import qualified Dhall.Set as Set
import qualified Dhall.Syntax as Syntax

-- | Strict CBOR of the αβ-normal form.  The input must already be resolved.
encodeNormalForm :: Expr s Void -> ByteString
encodeNormalForm = Lazy.toStrict . encodeNormalFormLazy

-- | Lazy CBOR of the αβ-normal form.  The input must already be resolved.
encodeNormalFormLazy :: Expr s Void -> Lazy.ByteString
encodeNormalFormLazy expression =
    Write.toLazyByteString
        (encodeVal (envNames Empty) (eval Empty (Syntax.denote expression)))

encodeVal :: Names -> Val Void -> Encoding
encodeVal env val =
    case collectApps val of
        (fun, args@(_:_)) ->
            encodeListN
                (2 + length args)
                (Encoding.encodeInt 0 : encodeHead env fun : map (encodeVal env) args)
        (fun, []) ->
            encodeHead env fun

-- | Collect a stuck application spine, dropping 'VPrimVar' arguments the
-- same way quoting does.
collectApps :: Val a -> (Val a, [Val a])
collectApps = go []
  where
    go args (VApp fun VPrimVar) = go args fun
    go args (VApp fun arg) = go (arg : args) fun
    go args fun = (fun, args)

encodeHead :: Names -> Val Void -> Encoding
encodeHead env = \case
    VConst Type -> Encoding.encodeUtf8ByteArray "Type"
    VConst Kind -> Encoding.encodeUtf8ByteArray "Kind"
    VConst Sort -> Encoding.encodeUtf8ByteArray "Sort"

    VVar x level ->
        encodeAlphaVar env x (countNames x env - level - 1)

    VPrimVar ->
        error "Dhall.Binary.NormalForm: VPrimVar escaped quoting"

    VApp fun arg ->
        encodeVal env (VApp fun arg)

    VLam annotation closure ->
        encodeLambda env annotation closure

    VHLam info body ->
        encodeHLam env info body

    VPi annotation closure ->
        encodePi env annotation closure

    VHPi x annotation body ->
        encodeBoundPi env x annotation (body fresh)
      where
        fresh = VVar x (countNames x env)

    VBool -> Encoding.encodeUtf8ByteArray "Bool"
    VBoolLit b -> Encoding.encodeBool b
    VBoolAnd l r -> encodeOperator env 1 l r
    VBoolOr l r -> encodeOperator env 0 l r
    VBoolEQ l r -> encodeOperator env 2 l r
    VBoolNE l r -> encodeOperator env 3 l r
    VBoolIf t l r ->
        encodeList4
            (Encoding.encodeInt 14)
            (encodeVal env t)
            (encodeVal env l)
            (encodeVal env r)

    VBytes -> Encoding.encodeUtf8ByteArray "Bytes"
    VBytesLit b ->
        encodeList2 (Encoding.encodeInt 33) (Encoding.encodeBytes b)

    VNatural -> Encoding.encodeUtf8ByteArray "Natural"
    VNaturalLit n ->
        encodeList2
            (Encoding.encodeInt 15)
            (Encoding.encodeInteger (fromIntegral n))
    VNaturalFold a t u v ->
        encodeBuiltinApp env "Natural/fold" [a, t, u, v]
    VNaturalBuild t ->
        encodeBuiltinApp env "Natural/build" [t]
    VNaturalIsZero t ->
        encodeBuiltinApp env "Natural/isZero" [t]
    VNaturalEven t ->
        encodeBuiltinApp env "Natural/even" [t]
    VNaturalOdd t ->
        encodeBuiltinApp env "Natural/odd" [t]
    VNaturalToInteger t ->
        encodeBuiltinApp env "Natural/toInteger" [t]
    VNaturalShow t ->
        encodeBuiltinApp env "Natural/show" [t]
    VNaturalSubtract x y ->
        encodeBuiltinApp env "Natural/subtract" [x, y]
    VNaturalPlus l r -> encodeOperator env 4 l r
    VNaturalTimes l r -> encodeOperator env 5 l r

    VInteger -> Encoding.encodeUtf8ByteArray "Integer"
    VIntegerLit n ->
        encodeList2 (Encoding.encodeInt 16) (Encoding.encodeInteger n)
    VIntegerClamp t ->
        encodeBuiltinApp env "Integer/clamp" [t]
    VIntegerNegate t ->
        encodeBuiltinApp env "Integer/negate" [t]
    VIntegerShow t ->
        encodeBuiltinApp env "Integer/show" [t]
    VIntegerToDouble t ->
        encodeBuiltinApp env "Integer/toDouble" [t]

    VDouble -> Encoding.encodeUtf8ByteArray "Double"
    VDoubleLit n -> encodeDouble n
    VDoubleShow t ->
        encodeBuiltinApp env "Double/show" [t]

    VText -> Encoding.encodeUtf8ByteArray "Text"
    VTextLit chunks -> encodeTextLit env chunks
    VTextAppend l r -> encodeOperator env 6 l r
    VTextShow t ->
        encodeBuiltinApp env "Text/show" [t]
    VTextReplace a b c ->
        encodeBuiltinApp env "Text/replace" [a, b, c]

    VDate -> Encoding.encodeUtf8ByteArray "Date"
    VDateLiteral day ->
        encodeList4
            (Encoding.encodeInt 30)
            (Encoding.encodeInt (fromInteger year))
            (Encoding.encodeInt month)
            (Encoding.encodeInt dayOfMonth)
      where
        (year, month, dayOfMonth) = Time.toGregorian day
    VDateShow t ->
        encodeBuiltinApp env "Date/show" [t]

    VTime -> Encoding.encodeUtf8ByteArray "Time"
    VTimeLiteral hh mm ss fraction precision ->
        encodeTimeLiteral hh mm ss fraction precision
    VTimeShow t ->
        encodeBuiltinApp env "Time/show" [t]

    VTimeZone -> Encoding.encodeUtf8ByteArray "TimeZone"
    VTimeZoneLiteral zone ->
        encodeTimeZone zone
    VTimeZoneShow t ->
        encodeBuiltinApp env "TimeZone/show" [t]

    VList t ->
        encodeBuiltinApp env "List" [t]
    VListLit annotation elements ->
        encodeListLit env annotation elements
    VListAppend l r -> encodeOperator env 7 l r
    VListBuild a t ->
        encodeBuiltinApp env "List/build" [a, t]
    VListFold a l t u v ->
        encodeBuiltinApp env "List/fold" [a, l, t, u, v]
    VListLength a t ->
        encodeBuiltinApp env "List/length" [a, t]
    VListHead a t ->
        encodeBuiltinApp env "List/head" [a, t]
    VListLast a t ->
        encodeBuiltinApp env "List/last" [a, t]
    VListIndexed a t ->
        encodeBuiltinApp env "List/indexed" [a, t]
    VListReverse a t ->
        encodeBuiltinApp env "List/reverse" [a, t]

    VOptional a ->
        encodeBuiltinApp env "Optional" [a]
    VSome t ->
        encodeList3
            (Encoding.encodeInt 5)
            Encoding.encodeNull
            (encodeVal env t)
    VNone t ->
        encodeBuiltinApp env "None" [t]

    VRecord fields ->
        encodeList2 (Encoding.encodeInt 7) (encodeMap env fields)
    VRecordLit fields ->
        encodeList2 (Encoding.encodeInt 8) (encodeMap env fields)
    VUnion alternatives ->
        encodeList2 (Encoding.encodeInt 11) (encodeUnion env alternatives)

    VCombine _ l r -> encodeOperator env 8 l r
    VCombineTypes l r -> encodeOperator env 10 l r
    VPrefer l r -> encodeOperator env 9 l r
    VMerge t u Nothing ->
        encodeList3
            (Encoding.encodeInt 6)
            (encodeVal env t)
            (encodeVal env u)
    VMerge t u (Just annotation) ->
        encodeList4
            (Encoding.encodeInt 6)
            (encodeVal env t)
            (encodeVal env u)
            (encodeVal env annotation)
    VToMap t Nothing ->
        encodeList2 (Encoding.encodeInt 27) (encodeVal env t)
    VToMap t (Just annotation) ->
        encodeList3
            (Encoding.encodeInt 27)
            (encodeVal env t)
            (encodeVal env annotation)
    VShowConstructor t ->
        encodeList2 (Encoding.encodeInt 34) (encodeVal env t)

    VField t k ->
        encodeList3
            (Encoding.encodeInt 9)
            (encodeVal env t)
            (Encoding.encodeString k)
    VInject alternatives k Nothing ->
        encodeVal env (VField (VUnion alternatives) k)
    VInject alternatives k (Just payload) ->
        encodeVal env (VApp (VField (VUnion alternatives) k) payload)
    VProject t (Left labels) ->
        encodeListN
            (2 + length (Set.toList labels))
            ( Encoding.encodeInt 10
            : encodeVal env t
            : map Encoding.encodeString (Set.toList labels)
            )
    VProject t (Right annotation) ->
        encodeList3
            (Encoding.encodeInt 10)
            (encodeVal env t)
            (encodeList1 (encodeVal env annotation))
    VAssert t ->
        encodeList2 (Encoding.encodeInt 19) (encodeVal env t)
    VEquivalent l r -> encodeOperator env 12 l r
    VWith record labels value ->
        encodeList4
            (Encoding.encodeInt 29)
            (encodeVal env record)
            (encodeList (fmap encodeWithComponent labels))
            (encodeVal env value)
    VEmbed v ->
        absurd v

encodeLambda :: Names -> Val Void -> Closure Void -> Encoding
encodeLambda env annotation closure@(Closure x _ _) =
    encodeList3
        (Encoding.encodeInt 1)
        (encodeVal env annotation)
        (encodeVal (Bind env x) (instantiate closure fresh))
  where
    fresh = VVar x (countNames x env)

encodeHLam :: Names -> HLamInfo Void -> (Val Void -> Val Void) -> Encoding
encodeHLam env info body =
    case info of
        Prim ->
            encodeVal env (body VPrimVar)
        Typed x annotation ->
            encodeList3
                (Encoding.encodeInt 1)
                (encodeVal env annotation)
                (encodeVal (Bind env x) (body fresh))
          where
            fresh = VVar x (countNames x env)
        NaturalSubtractZero ->
            encodeBuiltinApp env "Natural/subtract" [VNaturalLit 0]
        TextReplaceEmpty ->
            encodeBuiltinApp env "Text/replace" [VTextLit (VChunks [] "")]
        TextReplaceEmptyArgument replacement ->
            encodeBuiltinApp
                env
                "Text/replace"
                [VTextLit (VChunks [] ""), replacement]

encodePi :: Names -> Val Void -> Closure Void -> Encoding
encodePi env annotation closure@(Closure x _ _) =
    encodeBoundPi env x annotation (instantiate closure fresh)
  where
    fresh = VVar x (countNames x env)

encodeBoundPi :: Names -> Text -> Val Void -> Val Void -> Encoding
encodeBoundPi env x annotation body =
    encodeList3
        (Encoding.encodeInt 2)
        (encodeVal env annotation)
        (encodeVal (Bind env x) body)

encodeBuiltinApp :: Names -> String -> [Val Void] -> Encoding
encodeBuiltinApp env builtin args =
    case filter (not . isPrimVar) args of
        [] ->
            encodeBuiltin builtin
        kept ->
            encodeListN
                (2 + length kept)
                ( Encoding.encodeInt 0
                : encodeBuiltin builtin
                : map (encodeVal env) kept
                )

encodeBuiltin :: String -> Encoding
encodeBuiltin = Encoding.encodeUtf8ByteArray . fromString

encodeOperator :: Names -> Int -> Val Void -> Val Void -> Encoding
encodeOperator env opcode l r =
    encodeList4
        (Encoding.encodeInt 3)
        (Encoding.encodeInt opcode)
        (encodeVal env l)
        (encodeVal env r)

encodeMap :: Names -> Map.Map Text (Val Void) -> Encoding
encodeMap env fields =
        Encoding.encodeMapLen (fromIntegral (Map.size fields))
    <>  Foldable.fold
            [ Encoding.encodeString k <> encodeVal env v
            | (k, v) <- Map.toList (Map.sort fields)
            ]

encodeUnion :: Names -> Map.Map Text (Maybe (Val Void)) -> Encoding
encodeUnion env alternatives =
        Encoding.encodeMapLen (fromIntegral (Map.size alternatives))
    <>  Foldable.fold
            [ Encoding.encodeString k <> encodeAlternative v
            | (k, v) <- Map.toList (Map.sort alternatives)
            ]
  where
    encodeAlternative Nothing = Encoding.encodeNull
    encodeAlternative (Just v) = encodeVal env v

encodeListLit
    :: Names
    -> Maybe (Val Void)
    -> Sequence.Seq (Val Void)
    -> Encoding
encodeListLit env annotation elements
    | Sequence.null elements =
        encodeList2 (Encoding.encodeInt label) encodedType
    | otherwise =
        encodeListN
            (2 + Sequence.length elements)
            ( Encoding.encodeInt 4
            : Encoding.encodeNull
            : map (encodeVal env) (Foldable.toList elements)
            )
  where
    (label, encodedType) = case annotation of
        Nothing ->
            (4, Encoding.encodeNull)
        Just (VApp (VList _) t) ->
            (4, encodeVal env t)
        Just (VList t) ->
            (4, encodeVal env t)
        Just t ->
            (28, encodeVal env t)

encodeTextLit :: Names -> VChunks Void -> Encoding
encodeTextLit _ (VChunks [] text) =
    encodeList2 (Encoding.encodeInt 18) (Encoding.encodeString text)
encodeTextLit env (VChunks chunks text) =
    encodeListN
        (2 + 2 * length chunks)
        ( Encoding.encodeInt 18
        : concatMap encodeChunk chunks
        ++ [Encoding.encodeString text]
        )
  where
    encodeChunk (prefix, value) =
        [Encoding.encodeString prefix, encodeVal env value]

encodeDouble :: DhallDouble -> Encoding
encodeDouble (DhallDouble n64)
    | useHalf = Encoding.encodeFloat16 n32
    | useFloat = Encoding.encodeFloat n32
    | otherwise = Encoding.encodeDouble n64
  where
    n32 = double2Float n64
    n16 = toHalf n32
    useFloat = n64 == float2Double n32
    useHalf = n64 == float2Double (fromHalf n16)

encodeTimeLiteral :: Word8 -> Word8 -> Word8 -> Integer -> Int -> Encoding
encodeTimeLiteral hh mm ss fraction precision =
    encodeList4
        (Encoding.encodeInt 31)
        (Encoding.encodeInt (fromIntegral hh))
        (Encoding.encodeInt (fromIntegral mm))
        ( Encoding.encodeTag 4
        <> encodeList2
            (Encoding.encodeInt exponent)
            encodedMantissa
        )
  where
    exponent = negate precision
    mantissa :: Integer
    mantissa = fromIntegral ss * 10 ^ precision + fraction
    encodedMantissa
        | fromIntegral (minBound :: Int) <= mantissa
        , mantissa <= fromIntegral (maxBound :: Int) =
            Encoding.encodeInt (fromInteger mantissa)
        | otherwise =
            Encoding.encodeInteger mantissa

encodeTimeZone :: Time.TimeZone -> Encoding
encodeTimeZone (Time.TimeZone minutes _ _) =
    encodeList4
        (Encoding.encodeInt 32)
        (Encoding.encodeBool sign)
        (Encoding.encodeInt hours)
        (Encoding.encodeInt mins)
  where
    sign = 0 <= minutes
    (hours, mins) = abs minutes `divMod` 60

encodeWithComponent :: WithComponent -> Encoding
encodeWithComponent WithQuestion = Encoding.encodeInt 0
encodeWithComponent (WithLabel k) = Encoding.encodeString k

-- | Encode a variable after α-normalization.  Bound names become @"_"@, so
-- the result is the integer index.  Free variables keep their original name.
encodeAlphaVar :: Names -> Text -> Int -> Encoding
encodeAlphaVar env name index =
    case alphaIndex name index env of
        Left alpha ->
            Encoding.encodeInt alpha
        Right (freeName, freeIndex)
            | freeName == "_" ->
                Encoding.encodeInt freeIndex
            | otherwise ->
                encodeList2
                    (Encoding.encodeString freeName)
                    (Encoding.encodeInt freeIndex)

alphaIndex :: Text -> Int -> Names -> Either Int (Text, Int)
alphaIndex topX topI names0 = go names0 topI 0
  where
    go (Bind env x) i acc
        | x == topX =
            if i == 0
                then Left acc
                else go env (i - 1) (acc + 1)
        | otherwise =
            go env i (acc + 1)
    go EmptyNames i _ =
        Right (topX, i)

isPrimVar :: Val a -> Bool
isPrimVar VPrimVar = True
isPrimVar _ = False

encodeList1 :: Encoding -> Encoding
encodeList1 a = Encoding.encodeListLen 1 <> a

encodeList2 :: Encoding -> Encoding -> Encoding
encodeList2 a b = Encoding.encodeListLen 2 <> a <> b

encodeList3 :: Encoding -> Encoding -> Encoding -> Encoding
encodeList3 a b c = Encoding.encodeListLen 3 <> a <> b <> c

encodeList4 :: Encoding -> Encoding -> Encoding -> Encoding -> Encoding
encodeList4 a b c d = Encoding.encodeListLen 4 <> a <> b <> c <> d

encodeListN :: Foldable f => Int -> f Encoding -> Encoding
encodeListN len xs =
    Encoding.encodeListLen (fromIntegral len) <> Foldable.fold xs

encodeList :: Foldable f => f Encoding -> Encoding
encodeList xs = encodeListN (length xs) xs
