{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE NamedFieldPuns     #-}
{-# LANGUAGE OverloadedLists    #-}
{-# LANGUAGE OverloadedStrings  #-}
{-# LANGUAGE QuasiQuotes        #-}
{-# LANGUAGE RecordWildCards    #-}
{-# LANGUAGE TypeFamilies       #-}
{-# LANGUAGE ViewPatterns       #-}

{-| This library only exports a single `dhallToNix` function for translating a
    Dhall syntax tree to a Nix syntax tree for the @hnix@ library

    See the @dhall@ package if you would like to transform Dhall source code
    into a Dhall syntax tree.  Similarly, see the @hnix@ package if you would
    like to translate a Nix syntax tree into Nix source code.

    This package also provides a @dhall-to-nix@ executable which you can use to
    compile Dhall source code directly to Nix source code for your convenience.

    Any Dhall expression can be converted into an equivalent Nix expression.
    For example, Dhall records can be converted into Nix records:

> $ dhall-to-nix <<< "{ foo = 1, bar = True }"
> { bar = true; foo = 1; }

    ... and you can also convert Dhall functions to Nix functions, too:

> $ dhall-to-nix <<< "λ(x : Bool) → x == False"
> x: x == false

    Many Dhall expressions have a straightforward translation to Nix expressions
    but there are some translations that are not as obvious.  The following
    section documents these trickier conversions:

    First, all Dhall types translate to an empty record:

> $ dhall-to-nix <<< "Integer"
> {}

    Polymorphic Dhall functions translate to Nix functions that ignore their
    type argument:

> $ dhall-to-nix <<< "List/head"
> t: xs: if xs == []
>       then null
>       else builtins.head xs

    `Optional` values translate to @null@ if missing or the unwrapped value if
    present:

> $ dhall-to-nix <<< "None Natural"
> null

> $ dhall-to-nix <<< "Some 1"
> 1

    Because of that encoding, @merge@ on an @Optional@ cannot use the same
    Church-encoded application as a union.  Instead it becomes a null check:

> $ dhall-to-nix <<< "λ(v : Optional Natural) → merge { None = 0, Some = λ(n : Natural) → n } v"
> v:
>   if v == null then 0 else (n: n) v

    The compiler distinguishes this from a union whose alternatives happen to
    be named @None@/@Some@ by re-typechecking the @merge@ scrutinee:

> $ dhall-to-nix <<< "λ(u : < None | Some : Natural >) → merge { None = 0, Some = λ(n : Natural) → n } u"
> u:
>   u { None = 0; Some = n: n; }

    Unions are Church-encoded as functions of a handler record (Nix has no
    sum types).  A constructor becomes a function that selects and applies the
    matching handler; @merge handlers u@ is just @u handlers@:

> $ dhall-to-nix <<< "< Left : Bool | Right : Natural >.Left True"
> u:
>   u.Left true

> $ dhall-to-nix <<< "λ(u : < Left : Bool | Right : Natural >) → merge { Left = λ(b : Bool) → 0, Right = λ(n : Natural) → n } u"
> u:
>   u { Left = b: 0; Right = n: n; }

    Nix binds field selection more tightly than function application, so a field
    projection of a call is parenthesized:

> $ dhall-to-nix <<< "λ(fn : Text → { a : Text }) → (fn \"hi\").a"
> fn:
>   (fn "hi").a

    Also, all Dhall expressions are normalized before translation to Nix:

> $ dhall-to-nix <<< "True == False"
> false

    You can use the @dhall-to-nix@ executable within Nix to assemble Nix
    expressions from Dhall expressions using the following @dhallToNix@ utility
    function:

> dhallToNix = code :
>   let
>     file = builtins.toFile "dhall-expr" code;
>
>     drv = pkgs.stdenv.mkDerivation {
>       name = "dhall-expr-as-nix";
>
>       buildCommand = ''
>         dhall-to-nix <<< "${file}" > $out
>       '';
>
>       buildInputs = [ pkgs.haskellPackages.dhall-nix ];
>     };
>   in
>     import "${drv}";
-}

module Dhall.Nix (
    -- * Dhall to Nix
      dhallToNix
    , prettyNix

    -- * Exceptions
    , CompileError(..)
    ) where

import Control.Exception (Exception)
import Data.Fix (Fix (..), foldFix)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Text (Text)
import qualified  Data.Text as Text
import Data.Traversable (for)
import Data.Typeable (Typeable)
import Data.Void (Void, absurd)
import Lens.Micro (toListOf, rewriteOf, traverseOf)
import Prettyprinter (Doc)
import Numeric (showHex)
import Data.Char (ord, isDigit, isAsciiLower, isAsciiUpper)

import Dhall.Context (Context)
import Dhall.Core
    ( Binding (..)
    , Chunks (..)
    , DhallDouble (..)
    , Expr (..)
    , FieldSelection (..)
    , FunctionBinding (..)
    , MultiLet (..)
    , PreferAnnotation (..)
    , Var (..)
    , WithComponent (..)
    )

import Nix.Expr
    ( Antiquoted (..)
    , NExpr
    , NExprF (NStr, NSet)
    , Recursivity (NonRecursive)
    , Binding (NamedVar)
    , NKeyName (..)
    , NString (..)
    , Params (Param)
    , VarName(..)
    , ($!=)
    , ($&&)
    , ($*)
    , ($+)
    , ($++)
    , ($-)
    , ($/)
    , ($//)
    , ($<)
    , ($<=)
    , ($==)
    , ($==)
    , ($||)
    , (==>)
    , (@.)
    , (@@)
    )

import qualified Data.Map
import qualified Data.Text
import qualified Dhall.Context
import qualified Dhall.Core
import qualified Dhall.Map
import qualified Dhall.Pretty
import qualified Dhall.TypeCheck
import qualified NeatInterpolation
import qualified Nix
import qualified Nix.Pretty

{-| This is the exception type for all possible errors that might arise when
    translating the Dhall syntax tree to the Nix syntax tree
-}
data CompileError
    = CannotReferenceShadowedVariable Var
    -- ^ Nix does not provide a way to reference a shadowed variable
    | CannotProjectByType
    -- ^ We currently do not support threading around type information
    | CannotShowConstructor
    -- ^ We currently do not support the `showConstructor` keyword
    | BytesUnsupported
    -- ^ The Nix language does not support arbitrary bytes (most notably: null
    --   bytes)
    | CannotTypecheck Text
    -- ^ Re-typechecking a @merge@ scrutinee failed while compiling to Nix
    deriving (Typeable)

instance Show CompileError where
    show (CannotReferenceShadowedVariable v) =
        Data.Text.unpack [NeatInterpolation.text|
$_ERROR: Cannot reference shadowed variable

Explanation: Whenever you introduce two variables of the same name, the latter
variable takes precedence:


                                  This ❰x❱ ...
                                  ⇩
    ┌───────────────────────────────┐
    │ λ(x : Text) → λ(x : Text) → x │
    └───────────────────────────────┘
                      ⇧
                      ... refers to this ❰x❱


The former variable is "shadowed":


    ┌───────────────────────────────┐
    │ λ(x : Text) → λ(x : Text) → x │
    └───────────────────────────────┘
        ⇧
        This ❰x❱ is shadowed


... and Dhall lets you reference shadowed variables using the ❰@❱ notation:


                                  This ❰x❱ ...
                                  ⇩
    ┌─────────────────────────────────┐
    │ λ(x : Text) → λ(x : Text) → x@1 │
    └─────────────────────────────────┘
        ⇧
        ... now refers to this ❰x❱


However, the Nix language does not let you reference shadowed variables and
there is nothing analogous to ❰@❱ in Nix

Your code contains the following expression:

↳ $txt

... which references a shadowed variable and therefore cannot be translated to
Nix
|]
      where
        txt = Dhall.Core.pretty v

    show CannotProjectByType =
        Data.Text.unpack [NeatInterpolation.text|
$_ERROR: Cannot project by type

The ❰dhall-to-nix❱ compiler does not support projecting out a subset of a record
by the expected type (i.e. ❰someRecord.(someType)❱
    |]

    show CannotShowConstructor =
        Data.Text.unpack [NeatInterpolation.text|
$_ERROR: Cannot translate the ❰showConstructor❱ keyword

The ❰dhall-to-nix❱ compiler does not support the ❰showConstructor❱ keyword.

In theory this keyword shouldn't need to be translated anyway since the keyword
doesn't survive β-normalization, so if you see this error message there might be
an internal error in ❰dhall-to-nix❱ that you should report.
    |]

    show BytesUnsupported =
        Data.Text.unpack [NeatInterpolation.text|
$_ERROR: Cannot translate ❰Bytes❱ to Nix

Explanation: The Nix language does not support bytes literals
    |]

    show (CannotTypecheck txt) =
        Data.Text.unpack [NeatInterpolation.text|
$_ERROR: The compiler reported an error during type-checking:

$txt
    |]

_ERROR :: Data.Text.Text
_ERROR = "\ESC[1;31mError\ESC[0m"

instance Exception CompileError

{-| Convert a Dhall expression to the equivalent Nix expression

>>> :set -XOverloadedStrings
>>> dhallToNix (Lam "x" Natural (Lam "y" Natural (NaturalPlus "x" "y")))
Right (NAbs (Param "x") (NAbs (Param "y") (NBinary NPlus (NSym "x") (NSym "y"))))
>>> fmap Nix.Pretty.prettyNix it
Right x: y: x + y

    Precondition: You must first type-check the Dhall expression before passing
    the expression to `dhallToNix`
-}
dhallToNix :: Expr s Void -> Either CompileError NExpr
dhallToNix e = do
    -- `denote` forgets source spans so re-typechecking @merge@ scrutinees does
    -- not require a `Pretty s` constraint.
    annotated <- annotateMergeScrutinees Dhall.Context.empty
        -- TODO: read the canonical graph instead of materializing an 'Expr'.
        (Dhall.Core.denote (rewriteShadowed (Dhall.Core.normalizeToExprLegacy e)))
    loop' Data.Map.empty annotated
  where
    untranslatable = Nix.attrsE []

    increment x = Data.Map.insertWith (+) x 1

    -- Nix translations for free predefined functions (leftover De Bruijn index 0).
    nixPredefined :: Text -> Maybe NExpr
    nixPredefined "Natural/fold" = Just $
        let naturalFold =
                    "n"
                ==> "t"
                ==> "succ"
                ==> "zero"
                ==> Nix.mkIf ("n" $<= Nix.mkInt 0)
                        "zero"
                        (   "succ"
                        @@  (   "naturalFold"
                            @@  ("n" $- Nix.mkInt 1)
                            @@  "t"
                            @@  "succ"
                            @@  "zero"
                            )
                        )
        in  Nix.letsE [ ("naturalFold", naturalFold) ] "naturalFold"
    nixPredefined "Natural/build" = Just
        (   "k"
        ==> (   "k"
            @@  untranslatable
            @@  ("n" ==> ("n" $+ Nix.mkInt 1))
            @@  Nix.mkInt 0
            )
        )
    nixPredefined "Natural/isZero" = Just ("n" ==> ("n" $== Nix.mkInt 0))
    nixPredefined "Natural/even" = Just ("n" ==> ("n" $/ Nix.mkInt 2) $* Nix.mkInt 2 $== "n")
    nixPredefined "Natural/odd" = Just ("n" ==> ("n" $/ Nix.mkInt 2) $* Nix.mkInt 2 $!= "n")
    nixPredefined "Natural/show" = Just "toString"
    nixPredefined "Natural/subtract" = Just
        (   "x"
        ==> "y"
        ==> Nix.letE "z" ("y" $- "x")
                (Nix.mkIf ("z" $< Nix.mkInt 0) (Nix.mkInt 0) "z")
        )
    nixPredefined "Natural/toInteger" = Just ("n" ==> "n")
    nixPredefined "Integer/clamp" = Just ("x" ==> Nix.mkIf (Nix.mkInt 0 $<= "x") "x" (Nix.mkInt 0))
    nixPredefined "Integer/negate" = Just ("x" ==> (Nix.mkInt 0 $- "x"))
    nixPredefined "Integer/show" = Just $
        let e0 = "toString" @@ "x"
        in  "x" ==> Nix.mkIf (Nix.mkInt 0 $<= "x") (Nix.mkStr "+" $+ e0) e0
    nixPredefined "Integer/toDouble" = Just ("x" ==> "x")
    nixPredefined "Double/show" = Just "toString"
    nixPredefined "Text/replace" = Just
        (   "needle"
        ==> "replacement"
        ==> "haystack"
        ==> ("builtins" @. "replaceStrings" @@ Nix.mkList [ "needle" ] @@ Nix.mkList [ "replacement" ] @@ "haystack")
        )
    nixPredefined "Text/show" = Just $
        let from =
                Nix.mkList
                    [ Nix.mkStr "\""
                    , Nix.mkStr "$"
                    , Nix.mkStr "\\"
                    , Nix.mkStr "\n"
                    , Nix.mkStr "\r"
                    , Nix.mkStr "\t"
                    ]
            to =
                Nix.mkList
                    [ Nix.mkStr "\\\""
                    , Nix.mkStr "\\u0024"
                    , Nix.mkStr "\\\\"
                    , Nix.mkStr "\\n"
                    , Nix.mkStr "\\r"
                    , Nix.mkStr "\\t"
                    ]
            replaced = "builtins" @. "replaceStrings" @@ from @@ to @@ "t"
            quoted = Nix.mkStr "\"" $+ replaced $+ Nix.mkStr "\""
        in  "t" ==> quoted
    nixPredefined "List/build" = Just
        (   "t"
        ==> "k"
        ==> (   "k"
            @@  untranslatable
            @@  ("x" ==> "xs" ==> (Nix.mkList ["x"] $++ "xs"))
            @@  Nix.mkList []
            )
        )
    nixPredefined "List/fold" = Just
        (   "t"
        ==> "xs"
        ==> "t"
        ==> "cons"
        ==> (   "builtins.foldl'"
            @@  (   "f"
                ==> "y"
                ==> "ys"
                ==> ("f" @@ ("cons" @@ "y" @@ "ys"))
                )
            @@  ("ys" ==> "ys")
            @@  "xs"
            )
        )
    nixPredefined "List/length" = Just ("t" ==> "builtins.length")
    nixPredefined "List/head" = Just
        (   "t"
        ==> "xs"
        ==> Nix.mkIf ("xs" $== Nix.mkList [])
                Nix.mkNull
                ("builtins.head" @@ "xs")
        )
    nixPredefined "List/last" = Just
        (   "t"
        ==> "xs"
        ==> Nix.mkIf ("xs" $== Nix.mkList [])
                Nix.mkNull
                (   "builtins.elemAt"
                @@ "xs"
                @@ (("builtins.length" @@ "xs") $- Nix.mkInt 1)
                )
        )
    nixPredefined "List/indexed" = Just
        (   "t"
        ==> "xs"
        ==> (   "builtins.genList"
            @@  (   "i"
                ==> Nix.attrsE
                        [ ("index", "i")
                        , ("value", "builtins.elemAt" @@ "xs" @@ "i")
                        ]
                )
            @@  ("builtins.length" @@ "xs")
            )
        )
    nixPredefined "List/reverse" = Just
        (   "t"
        ==> "xs"
        ==> Nix.letE "n" ("builtins.length" @@ "xs")
                (   "builtins.genList"
                @@  (   "i"
                    ==> (   "builtins.elemAt"
                        @@  "xs"
                        @@  ("n" $- "i" $- Nix.mkInt 1)
                        )
                    )
                @@  "n"
                )
        )
    -- Date/Time/TimeZone literals are modeled as strings in Nix.
    nixPredefined "Date/show" = Just ("date" ==> "date")
    nixPredefined "Time/show" = Just ("time" ==> "time")
    nixPredefined "TimeZone/show" = Just ("timeZone" ==> "timeZone")
    nixPredefined _ = Nothing

    -- This is an intermediate utility used to remove all occurrences of
    -- shadowing (since Nix does not support references to shadowed variables)
    --
    -- This finds how many bound variables of the same name that we need to
    -- descend past to reach the "deepest" reference to the current bound
    -- variable.  In other words, the result is the "depth" of the deepest
    -- reference.
    --
    -- If `Nothing` then the current bound variable doesn't need to be renamed.
    -- If any other number, then rename the variable to include the maximum
    -- depth.
    maximumDepth :: Var -> Expr s Void -> Maybe Int
    maximumDepth v@(V x n) (Lam _ FunctionBinding {functionBindingVariable = x', functionBindingAnnotation = a} b)
        | x == x' =
            max (maximumDepth v a) (fmap (+ 1) (maximumDepth (V x (n + 1)) b))
    maximumDepth v@(V x n) (Pi _ x' a b)
        | x == x' =
            max (maximumDepth v a) (fmap (+ 1) (maximumDepth (V x (n + 1)) b))
    maximumDepth (V x n) (Let (Binding { variable = x' }) a)
        | x == x' = fmap (+ 1) (maximumDepth (V x (n + 1)) a)
    maximumDepth v (Var v')
        | v == v' = Just 0
    maximumDepth v expression =
        foldr max Nothing
            (map
                (maximumDepth v)
                (toListOf Dhall.Core.subExpressions expression)
            )

    -- Higher-level utility that builds on top of `maximumDepth` to rename a
    -- variable if there are shadowed references to that variable
    rename :: (Text, Expr s Void) -> Maybe (Text, Expr s Void)
    rename (x, expression) =
        case maximumDepth (V x 0) expression of
            Nothing ->
                Nothing
            Just 0 ->
                Nothing
            Just n ->
                Just
                  ( x'
                  , Dhall.Core.subst (V x 0) (Var (V x' 0)) (Dhall.Core.shift 1 (V x' 0) expression)
                  )
              where
                x' = x <> Data.Text.pack (show n)

    renameShadowed :: Expr s Void -> Maybe (Expr s Void)
    renameShadowed (Lam cs FunctionBinding { functionBindingVariable = x, functionBindingAnnotation = a} b) = do
        (x', b') <- rename (x, b)

        return (Lam cs (Dhall.Core.makeFunctionBinding x' a) b')
    renameShadowed (Pi cs x a b) = do
        (x', b') <- rename (x, b)

        return (Pi cs x' a b')
    renameShadowed (Let Binding{ variable = x, .. } a) = do
        (x' , a') <- rename (x, a)

        return (Let Binding{ variable = x', .. } a')
    renameShadowed _ =
        Nothing

    -- Even higher-level utility that renames all shadowed references
    rewriteShadowed =
        rewriteOf Dhall.Core.subExpressions renameShadowed

    loop' _bound (Const _) = return untranslatable
    loop' bound (Var (V a n))
        | n == binders, Just nix <- nixPredefined a =
            return nix
        | n == 0 =
            return (Nix.mkSym (zEncodeSymbol a))
        | otherwise =
            Left (CannotReferenceShadowedVariable (V a n))
      where
        binders = Data.Map.findWithDefault 0 a bound
    loop' bound (Lam _ FunctionBinding { functionBindingVariable = a } c) = do
        c' <- loop' (increment a bound) c
        return (Param (VarName $ zEncodeSymbol a) ==> c')
    loop' _bound (Pi _ _ _ _) = return untranslatable
    loop' _bound (App None _) =
      return Nix.mkNull
    loop' bound (App (Field (Union _kts) (Dhall.Core.fieldSelectionLabel -> k)) v) = do
        v' <- loop' bound v
        return (unionChoice (VarName k) (Just v'))
    loop' bound (App a b) = do
        a' <- loop' bound a
        b' <- loop' bound b
        return (a' @@ b')
    loop' bound (Let a0 b0) = do
        let MultiLet bindings b = Dhall.Core.multiLet a0 b0
        bindings' <- for bindings $ \Binding{ variable, value } -> do
          value' <- loop' bound value
          pure (zEncodeSymbol variable, value')
        let bound' = foldl (\m Binding{ variable } -> increment variable m) bound bindings
        b' <- loop' bound' b
        return (Nix.letsE (toList bindings') b')
    loop' bound (Annot a _) = loop' bound a
    loop' _bound Bool = return untranslatable
    loop' _bound (BoolLit b) = return (Nix.mkBool b)
    loop' bound (BoolAnd a b) = do
        a' <- loop' bound a
        b' <- loop' bound b
        return (a' $&& b')
    loop' bound (BoolOr a b) = do
        a' <- loop' bound a
        b' <- loop' bound b
        return (a' $|| b')
    loop' bound (BoolEQ a b) = do
        a' <- loop' bound a
        b' <- loop' bound b
        return (a' $== b')
    loop' bound (BoolNE a b) = do
        a' <- loop' bound a
        b' <- loop' bound b
        return (a' $!= b')
    loop' bound (BoolIf a b c) = do
        a' <- loop' bound a
        b' <- loop' bound b
        c' <- loop' bound c
        return (Nix.mkIf a' b' c')
    loop' _bound Bytes = return untranslatable
    loop' _bound (BytesLit _) = do
        Left BytesUnsupported
    loop' _bound Natural = return untranslatable
    loop' _bound (NaturalLit n) = return (Nix.mkInt (fromIntegral n))
    loop' bound (NaturalPlus a b) = do
        a' <- loop' bound a
        b' <- loop' bound b
        return (a' $+ b')
    loop' bound (NaturalTimes a b) = do
        a' <- loop' bound a
        b' <- loop' bound b
        return (a' $* b')
    loop' _bound Integer = return untranslatable
    loop' _bound (IntegerLit n) = return (Nix.mkInt n)
    loop' _bound Double = return untranslatable
    loop' _bound (DoubleLit (DhallDouble n)) = return (Nix.mkFloat (realToFrac n))
    loop' _bound Text = return untranslatable
    loop' bound (TextLit (Chunks abs_ c)) = do
        let process (a, b) = do
                b' <- loop' bound b
                return [Plain a, Antiquoted b']
        abs' <- mapM process abs_

        let chunks = concat abs' ++ [Plain c]
        return (Fix (NStr (DoubleQuoted chunks)))
    loop' bound (TextAppend a b) = do
        a' <- loop' bound a
        b' <- loop' bound b
        return (a' $+ b')
    loop' _bound Date = return untranslatable
    loop' _bound Time = return untranslatable
    loop' _bound TimeZone = return untranslatable
    loop' _bound List = return ("t" ==> untranslatable)
    loop' bound (ListAppend a b) = do
        a' <- loop' bound a
        b' <- loop' bound b
        return (a' $++ b')
    loop' bound (ListLit _ bs) = do
        bs' <- mapM (loop' bound) (toList bs)
        return (Nix.mkList bs')
    loop' _bound Optional = return ("t" ==> untranslatable)
    loop' bound (Some a) = loop' bound a
    loop' _bound None = return ("t" ==> Nix.mkNull)
    loop' _bound t
        | Just text <- Dhall.Pretty.temporalToText t = do
            loop' _bound (Dhall.Core.TextLit (Dhall.Core.Chunks [] text))
    -- The next three cases are not necessary, because they are handled by the
    -- previous case
    loop' _bound DateLiteral{} = undefined
    loop' _bound TimeLiteral{} = undefined
    loop' _bound TimeZoneLiteral{} = undefined
    loop' _bound (Record _) = return untranslatable
    loop' bound (RecordLit a) = do
        a' <- traverse (loop' bound . Dhall.Core.recordFieldValue) a
        return (nixAttrs (Dhall.Map.toList a'))
      where
        -- nonrecursive attrset that uses correctly quoted keys
        -- see https://github.com/dhall-lang/dhall-haskell/issues/2414
        nixAttrs pairs =
          Fix $ NSet NonRecursive $
          (\(key, val) -> NamedVar ((mkDoubleQuotedIfNecessary (VarName key)) :| []) val Nix.nullPos)
          <$> pairs
    loop' _bound (Union _) = return untranslatable
    loop' bound (Combine _ _ a b) = do
        a' <- loop' bound a
        b' <- loop' bound b

        let defL = "builtins.hasAttr" @@ "k" @@ "kvsL"
        let defR = "builtins.hasAttr" @@ "k" @@ "kvsR"
        let valL = "builtins.getAttr" @@ "k" @@ "kvsL"
        let valR = "builtins.getAttr" @@ "k" @@ "kvsR"

        let toNameValue v =
                Nix.mkList [ Nix.attrsE [ ("name", "k"), ("value", v) ] ]

        let toKeyVals =
                    "k"
                ==> Nix.mkIf defL
                        (Nix.mkIf defR
                            (Nix.mkIf
                                (   ("builtins.isAttrs" @@ valL)
                                $&& ("builtins.isAttrs" @@ valR)
                                )
                                (toNameValue ("combine" @@ valL @@ valR))
                                (toNameValue valR)
                            )
                            (toNameValue valL)
                        )
                        (Nix.mkIf defR
                            (toNameValue valR)
                            (Nix.mkList [])
                        )

        return
            (Nix.letE "combine"
                (   "kvsL"
                ==> "kvsR"
                ==> Nix.letsE
                        [ ( "ks"
                          ,     ("builtins.attrNames" @@ "kvsL")
                            $++ ("builtins.attrNames" @@ "kvsR")
                          )
                        , ("toKeyVals", toKeyVals)
                        ]
                        (   "builtins.listToAttrs"
                        @@  (   "builtins.concatLists"
                            @@  ("map" @@ "toKeyVals" @@ "ks")
                            )
                        )
                )
                ("combine" @@ a' @@ b')
            )
    loop' _bound (CombineTypes _ _ _) = return untranslatable
    loop' bound (Merge handlers union0 _) = do
        -- `Optional` is encoded as `null` / an unwrapped payload, whereas
        -- unions are Church-encoded functions.  Handler names alone cannot
        -- distinguish `Optional` from a union whose alternatives are also
        -- named `None` / `Some`, so `annotateMergeScrutinees` records the
        -- scrutinee type in an `Annot` wrapper before we get here.
        let (union, mTy) = peelScrutineeType union0
        case fmap (dropAnnot . Dhall.Core.normalizeToExprLegacy) mTy of
            Just (App Optional _) ->
                translateOptionalMerge handlers union
            Just (Union _) ->
                translateUnionMerge handlers union
            _ ->
                -- Fallback for an unexpected missing annotation: prefer
                -- constructor shape, then the historical union encoding.
                case dropAnnot union of
                    Some x -> do
                        handlers' <- loop' bound handlers
                        x' <- loop' bound x
                        return ((handlers' @. "Some") @@ x')
                    App None _ -> do
                        handlers' <- loop' bound handlers
                        return (handlers' @. "None")
                    _ ->
                        translateUnionMerge handlers union
      where
        translateUnionMerge hs u = do
            hs' <- loop' bound hs
            u' <- loop' bound u
            return (u' @@ hs')

        translateOptionalMerge hs u =
            case dropAnnot u of
                Some x -> do
                    hs' <- loop' bound hs
                    x' <- loop' bound x
                    return ((hs' @. "Some") @@ x')
                App None _ -> do
                    hs' <- loop' bound hs
                    return (hs' @. "None")
                _ ->
                    case dropAnnot hs of
                        RecordLit fields
                            | Just none <- Dhall.Core.recordFieldValue <$> Dhall.Map.lookup "None" fields
                            , Just some <- Dhall.Core.recordFieldValue <$> Dhall.Map.lookup "Some" fields
                            , Dhall.Map.size fields == 2 -> do
                                none' <- loop' bound none
                                some' <- loop' bound some
                                u' <- loop' bound u
                                return (nixOptionalMerge none' some' u')
                        _ -> do
                            hs' <- loop' bound hs
                            u' <- loop' bound u
                            return (nixOptionalMerge (hs' @. "None") (hs' @. "Some") u')
    loop' bound (ToMap a _) = do
        a' <- loop' bound a
        return
            (Nix.letE "kvs" a'
                (   "map"
                @@  (   "k"
                    ==> Nix.attrsE
                            [ ("mapKey", "k")
                            , ("mapValue", "builtins.getAttr" @@ "k" @@ "kvs")
                            ]
                    )
                @@  ("builtins.attrNames" @@ "kvs")
                )
            )
    loop' _bound (ShowConstructor _) = do
        Left CannotShowConstructor
    loop' bound (Prefer _ _ b c) = do
        b' <- loop' bound b
        c' <- loop' bound c
        return (b' $// c')
    loop' _bound (RecordCompletion a b) =
        loop' _bound (Annot (Prefer mempty PreferFromCompletion (Field a def) b) (Field a typ))
      where
        def = Dhall.Core.makeFieldSelection "default"
        typ = Dhall.Core.makeFieldSelection "Type"
    loop' _bound (Field (Union kts) (Dhall.Core.fieldSelectionLabel -> k)) =
        case Dhall.Map.lookup k kts of
            -- If the selected alternative has an associated payload, then we
            -- need introduce the partial application through an extra abstraction
            -- (here "x").
            --
            -- This translates `< Foo : T >.Foo` to `x: { Foo }: Foo x`
            Just (Just _) -> return ("x" ==> (unionChoice (VarName k) (Just "x")))
            _ -> return (unionChoice (VarName k) Nothing)
    loop' bound (Field a (Dhall.Core.fieldSelectionLabel -> b)) = do
        a' <- loop' bound a
        return (Fix (Nix.NSelect Nothing a' (mkDoubleQuotedIfNecessary (VarName b) :| [])))
    loop' bound (Project a (Left b)) = do
        a' <- loop' bound a
        return (Nix.mkNonRecSet [ Nix.inheritFrom a' (fmap VarName b) ])
    loop' _bound (Project _ (Right _)) =
        Left CannotProjectByType
    loop' _bound (Assert _) =
        return untranslatable
    loop' _bound (Equivalent _ _ _) =
        return untranslatable
    loop' bound (With a (WithLabel k :| []) b) = do
        a' <- loop' bound a
        b' <- loop' bound b

        return (a' $// Nix.attrsE [(k, b')])
    loop' bound (With a (WithLabel k :| k' : ks) b) = do
        a' <- loop' bound a
        b' <- loop' bound (With (Field "_" (FieldSelection Nothing k Nothing)) (k' :| ks) (Dhall.Core.shift 1 "_" b))

        return (Nix.letE "_" a' ("_" $// Nix.attrsE [(k, b')]))
    loop' bound (With a (WithQuestion :| []) b) = do
        a' <- loop' bound a
        b' <- loop' bound b
        return (Nix.mkIf (a' $== Nix.mkNull) Nix.mkNull b')
    loop' bound (With a (WithQuestion :| k : ks) b) = do
        a' <- loop' bound a
        b' <- loop' bound (With "_" (k :| ks) (Dhall.Core.shift 1 "_" b))
        return (Nix.letE "_" a' (Nix.mkIf (a' $== Nix.mkNull) Nix.mkNull b'))
    loop' bound (ImportAlt a _) = loop' bound a
    loop' bound (Note _ b) = loop' bound b
    loop' _bound (Embed x) = absurd x

{-| Pretty-print a Nix expression produced by `dhallToNix`.

    Nix binds attribute selection more tightly than function application, so
    @f x.a@ means @f (x.a)@.  @hnix@'s printer treats those two operators as
    the same left-associative precedence, and therefore emits @f x.a@ for a
    selection whose base is an application.  That is the wrong Nix program.

    This printer keeps @hnix@'s layout for every other construct, and inserts
    parentheses around an application used as a selection base:

>>> import qualified Dhall.Core
>>> import qualified Dhall.Import
>>> import qualified Dhall.Parser
>>> expr <- Dhall.Import.assertNoImports =<< Dhall.Core.throws (Dhall.Parser.exprFromText "(test)" "\\(fn : Text -> Text -> { a : Text }) -> let out = fn \"a word\" \"another word\" in out.a")
>>> fmap prettyNix (dhallToNix expr)
Right fn:
  (fn "a word" "another word").a
-}
prettyNix :: NExpr -> Doc ann
prettyNix = Nix.Pretty.prettyNix . parenthesizeSelectApps
  where
    -- Selection of an application is printed by turning the application into
    -- an atomic symbol whose text already contains parentheses.  A symbol is
    -- a simple expression, so the printer will not wrap it again, and the
    -- surrounding selection keeps selection precedence for its own context.
    parenthesizeSelectApps :: NExpr -> NExpr
    parenthesizeSelectApps = foldFix rewrite
      where
        rewrite (Nix.NSelect alt base path)
            | isApplication base =
                Fix (Nix.NSelect alt (parenthesize base) path)
        rewrite expr =
            Fix expr

        isApplication (Fix (Nix.NApp _ _)) = True
        isApplication _                     = False

        parenthesize expr =
            Nix.mkSym
                ( "("
                <> Text.pack (show (Nix.Pretty.prettyNix expr))
                <> ")"
                )

-- | Strip source notes and type ascriptions so that `Merge` can match on the
-- underlying constructor.
dropAnnot :: Expr s a -> Expr s a
dropAnnot (Note _ e) = dropAnnot e
dropAnnot (Annot e _) = dropAnnot e
dropAnnot e = e

-- | Read the scrutinee type recorded by 'annotateMergeScrutinees', if present.
peelScrutineeType :: Expr s a -> (Expr s a, Maybe (Expr s a))
peelScrutineeType (Note _ e) = peelScrutineeType e
peelScrutineeType (Annot e ty) = (e, Just ty)
peelScrutineeType e = (e, Nothing)

{-| Annotate every @merge@ scrutinee with its type.

    This is a small alternative to threading a type-checking context through
    the entire Nix translation: only binder forms update the context, and only
    @merge@ nodes are rewritten.  The resulting 'Annot' wrappers let the Nix
    pass distinguish @Optional@ from unions that also use the @None@/@Some@
    labels.
-}
annotateMergeScrutinees
    :: Context (Expr Void Void)
    -> Expr Void Void
    -> Either CompileError (Expr Void Void)
annotateMergeScrutinees = go
  where
    go
        :: Context (Expr Void Void)
        -> Expr Void Void
        -> Either CompileError (Expr Void Void)
    go ctx (Lam cs fb@FunctionBinding{ functionBindingVariable = x, functionBindingAnnotation = a } b) = do
        a' <- go ctx a
        b' <- go (Dhall.Context.insert x a ctx) b
        return (Lam cs fb{ functionBindingAnnotation = a' } b')
    go ctx (Pi cs x a b) = do
        a' <- go ctx a
        b' <- go (Dhall.Context.insert x a ctx) b
        return (Pi cs x a' b')
    go ctx (Let binding@Binding{ variable, value, annotation } body) = do
        value' <- go ctx value
        annotation' <- case annotation of
            Nothing ->
                return Nothing
            Just (src, ty) -> do
                ty' <- go ctx ty
                return (Just (src, ty'))
        ty <- case annotation of
            Just (_, tyExpr) ->
                return tyExpr
            Nothing ->
                case Dhall.TypeCheck.typeWith ctx value of
                    Left err ->
                        Left (CannotTypecheck (Data.Text.pack (show err)))
                    Right inferred ->
                        return inferred
        body' <- go (Dhall.Context.insert variable ty ctx) body
        return (Let binding{ value = value', annotation = annotation' } body')
    go ctx (Merge handlers union tyAnnotation) = do
        handlers' <- go ctx handlers
        union' <- go ctx union
        tyAnnotation' <- traverse (go ctx) tyAnnotation
        case Dhall.TypeCheck.typeWith ctx union of
            Left err ->
                Left (CannotTypecheck (Data.Text.pack (show err)))
            Right ty ->
                return (Merge handlers' (Annot union' (Dhall.Core.denote ty)) tyAnnotation')
    go ctx expression =
        traverseOf Dhall.Core.subExpressions (go ctx) expression

-- | Translate @merge { None = none, Some = some } union@ once the handlers have
-- already been compiled.
nixOptionalMerge :: NExpr -> NExpr -> NExpr -> NExpr
nixOptionalMerge none' some' union' =
    Nix.mkIf (union' $== Nix.mkNull) none' (some' @@ union')

-- | Previously we turned @<Foo | Bar>.Foo@ into @{ Foo, Bar }: Foo@,
-- but this would not work with <Frob/Baz>.Frob/Baz (cause the slash is not a valid symbol char in nix)
-- so we generate @union: union."Frob/Baz"@ instead.
--
-- If passArgument is @Just@, pass the argument to the union selector.
unionChoice :: VarName -> Maybe NExpr -> NExpr
unionChoice chosenKey passArgument =
  let selector = Fix (Nix.NSelect Nothing (Nix.mkSym "u") (mkDoubleQuotedIfNecessary chosenKey :| []))
  in Nix.Param "u" ==>
     case passArgument of
       Nothing -> selector
       Just arg -> selector @@ arg


-- | Double-quote a field name (record or union). This makes sure it’s recognized as a valid name by nix, e.g. in
--
--  @{ "foo/bar" = 42; }."foo/bar" }@
--
-- where
--
-- @{ foo/bar = 42; }.foo/bar@ is not syntactically valid nix.
--
-- This is only done if necessary (where “necessary” is not super defined right now).
mkDoubleQuotedIfNecessary :: VarName -> NKeyName r
mkDoubleQuotedIfNecessary key@(VarName keyName) =
    if Text.all simpleChar keyName
    then StaticKey key
    else DynamicKey (Plain (DoubleQuoted [Plain keyName]))
    where
        simpleChar c = isAsciiLower c || isAsciiUpper c


-- | Nix does not support symbols like @foo/bar@, but they are allowed in dhall.
-- So if they happen, we need to encode them with an ASCII escaping scheme.
--
-- This is copied/inspired by the Z-Encoding scheme from GHC, see
-- https://hackage.haskell.org/package/zenc-0.1.2/docs/Text-Encoding-Z.html
--
-- Original Source is BSD-3-Clause, Copyright (c)2011, Jason Dagit
zEncodeSymbol :: Text -> Text
zEncodeSymbol = zEncodeString

-- | The basic encoding scheme is this:

--   * Alphabetic characters (upper and lower) and digits
--         all translate to themselves;
--         except 'Z', which translates to 'ZZ'
--         and    'z', which translates to 'zz'
--
--   * Most other printable characters translate to 'zx' or 'Zx' for some
--         alphabetic character x
--
--   * The others translate as 'znnnU' where 'nnn' is the decimal number
--         of the character
--
-- @
--         Before          After
--         --------------------------
--         Trak            Trak
--         foo-wib         foozmwib
--         \>               zg
--         \>1              zg1
--         foo\#            foozh
--         foo\#\#           foozhzh
--         foo\#\#1          foozhzh1
--         fooZ            fooZZ
--         :+              ZCzp
-- @
zEncodeString :: Text -> Text
zEncodeString cs = case Text.uncons cs of
    Nothing -> Text.empty
    Just (c, cs') ->
        encodeDigitChar c
        <> Text.concatMap encodeChar cs'

-- | Whether the given characters needs to be z-encoded.
needsEncoding :: Char -> Bool
needsEncoding 'Z' = True
needsEncoding 'z' = True
needsEncoding c   = not
                  ( isAsciiLower c
                  || isAsciiUpper c
                  || isDigit c )

-- If a digit is at the start of a symbol then we need to encode it.
encodeDigitChar :: Char -> Text
encodeDigitChar c | isDigit c = encodeAsUnicodeChar c
encodeDigitChar c             = encodeChar c

encodeChar :: Char -> Text
encodeChar c | not (needsEncoding c) = [c]     -- Common case first

encodeChar '('  = "ZL"
encodeChar ')'  = "ZR"
encodeChar '['  = "ZM"
encodeChar ']'  = "ZN"
encodeChar ':'  = "ZC"
encodeChar 'Z'  = "ZZ"
encodeChar 'z'  = "zz"
encodeChar '&'  = "za"
encodeChar '|'  = "zb"
encodeChar '^'  = "zc"
encodeChar '$'  = "zd"
encodeChar '='  = "ze"
encodeChar '>'  = "zg"
encodeChar '#'  = "zh"
encodeChar '.'  = "zi"
encodeChar '<'  = "zl"
-- we can’t allow @-@, because it is not valid at the start of a symbol
encodeChar '-'  = "zm"
encodeChar '!'  = "zn"
encodeChar '+'  = "zp"
encodeChar '\'' = "zq"
encodeChar '\\' = "zr"
encodeChar '/'  = "zs"
encodeChar '*'  = "zt"
-- We can allow @_@ because it can appear anywhere in a symbol
-- encodeChar '_'  = "zu"
encodeChar '%'  = "zv"
encodeChar c    = encodeAsUnicodeChar c

encodeAsUnicodeChar :: Char -> Text
encodeAsUnicodeChar c = 'z' `Text.cons` if isDigit (Text.head hex_str) then hex_str
                                                           else '0' `Text.cons` hex_str
  where hex_str = Text.pack $ showHex (ord c) "U"
