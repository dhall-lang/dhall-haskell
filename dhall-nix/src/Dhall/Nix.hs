{-# OPTIONS_GHC -Wno-unused-matches #-}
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
> b0: b0 == false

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
> b0:
>   if b0 == null then 0 else (b1: b1) b0

    The compiler distinguishes this from a union whose alternatives happen to
    be named @None@/@Some@ by re-typechecking the @merge@ scrutinee:

> $ dhall-to-nix <<< "λ(u : < None | Some : Natural >) → merge { None = 0, Some = λ(n : Natural) → n } u"
> b0:
>   b0 { None = 0; Some = b1: b1; }

    Unions are Church-encoded as functions of a handler record (Nix has no
    sum types).  A constructor becomes a function that selects and applies the
    matching handler; @merge handlers u@ is just @u handlers@:

> $ dhall-to-nix <<< "< Left : Bool | Right : Natural >.Left True"
> u:
>   u.Left true

> $ dhall-to-nix <<< "λ(u : < Left : Bool | Right : Natural >) → merge { Left = λ(b : Bool) → 0, Right = λ(n : Natural) → n } u"
> b0:
>   b0 { Left = b1: 0; Right = b2: b2; }

    Nix binds field selection more tightly than function application, so a field
    projection of a call is parenthesized:

> $ dhall-to-nix <<< "λ(fn : Text → { a : Text }) → (fn \"hi\").a"
> b1:
>   (b1 "hi").a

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
import Control.Monad.Trans.State.Strict (State, evalState, get, put)
import Data.Fix (Fix (..), foldFix)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Text (Text)
import qualified  Data.Text as Text
import Data.Typeable (Typeable)
import Data.Void (Void, absurd)
import Lens.Micro (toListOf, traverseOf)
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

>>> import qualified Dhall.Core
>>> import qualified Dhall.Parser
>>> expr <- Dhall.Core.throws (Dhall.Parser.exprFromText "(test)" "λ(x : Natural) → λ(y : Natural) → x + y")
>>> fmap Nix.Pretty.prettyNix (dhallToNix expr)
Right b0:
  b1:
    b0 + b1

    Precondition: You must first type-check the Dhall expression before passing
    the expression to `dhallToNix`
-}
dhallToNix :: Expr s Void -> Either CompileError NExpr
dhallToNix e = do
    -- Every binder gets a fresh name before emit. Nix symbols have no index,
    -- so a let right-hand side that still said @x@ would be captured by an
    -- inner @x@. `denote` drops source spans so re-typechecking a @merge@
    -- scrutinee does not need a `Pretty s` constraint.
    annotated <- annotateMergeScrutinees Dhall.Context.empty
        (uniquifyBinders (Dhall.Core.normalize e))
    go [] annotated
  where
    untranslatable = Nix.attrsE []

    uniquifyBinders :: Expr t a -> Expr Void a
    uniquifyBinders expression =
        evalState (renameBinders (freeNames e0) [] e0) (0 :: Int)
      where
        e0 = Dhall.Core.denote expression

    renameBinders
        :: Set Text
        -> [(Text, Text)]
        -> Expr Void a
        -> State Int (Expr Void a)
    renameBinders banned = goBind
      where
        goBind env (Lam cs fb b) = do
            dom <- goBind env (functionBindingAnnotation fb)
            u <- fresh
            body <- goBind ((functionBindingVariable fb, u) : env) b
            let fb' = fb
                    { functionBindingVariable = u
                    , functionBindingAnnotation = dom
                    }
            pure (Lam cs fb' body)
        goBind env (Pi cs x a b) = do
            a' <- goBind env a
            u <- fresh
            b' <- goBind ((x, u) : env) b
            pure (Pi cs u a' b')
        goBind env (Let b body) = do
            ann <- traverse (traverse (goBind env)) (annotation b)
            val <- goBind env (value b)
            u <- fresh
            body' <- goBind ((variable b, u) : env) body
            pure (Let b { annotation = ann, value = val, variable = u } body')
        goBind env (Var (V x i)) =
            pure $ case resolve x i env of
                Just u  -> Var (V u 0)
                Nothing -> Var (V x i)
        goBind env e' =
            traverseOf Dhall.Core.subExpressions (goBind env) e'

        fresh = do
            n <- get
            put (n + 1)
            let name = "b" <> Text.pack (show n)
            if Set.member name banned then fresh else pure name

        resolve _ _ [] = Nothing
        resolve x i ((n, u) : rest)
            | n == x    = if i == 0 then Just u else resolve x (i - 1) rest
            | otherwise = resolve x i rest

    freeNames :: Expr s a -> Set Text
    freeNames = goFree
      where
        goFree (Var (V n _)) = Set.singleton n
        goFree (Lam _ fb b) =
            Set.union
                (goFree (functionBindingAnnotation fb))
                (Set.delete (functionBindingVariable fb) (goFree b))
        goFree (Pi _ x a b) =
            Set.union (goFree a) (Set.delete x (goFree b))
        goFree (Let b body) =
            Set.union (goFree (value b))
                (Set.union
                    (maybe Set.empty (goFree . snd) (annotation b))
                    (Set.delete (variable b) (goFree body))
                )
        goFree e' =
            Set.unions (map goFree (toListOf Dhall.Core.subExpressions e'))

    go env0 e0 =
        let (env, e1) = Dhall.Core.exposeLets env0 e0
        in emit env e1

    emit env (Const _) = return untranslatable
    emit env (Var (V a 0)) = return (Nix.mkSym (zEncodeSymbol a))
    emit env (Var  a     ) = Left (CannotReferenceShadowedVariable a)
    emit env (Lam _ FunctionBinding { functionBindingVariable = a } c) = do
        c' <- go (Dhall.Core.OpenLam a : env) c
        return (Param (VarName $ zEncodeSymbol a) ==> c')
    emit env (Pi _ _ _ _) = return untranslatable
    emit env (App None _) =
      return Nix.mkNull
    emit env (App (Field base (Dhall.Core.fieldSelectionLabel -> k)) v)
        | Union _ <- snd (Dhall.Core.exposeLets env base) = do
        v' <- go env v
        return (unionChoice (VarName k) (Just v'))
    emit env (App a b) = do
        a' <- go env a
        b' <- go env b
        return (a' @@ b')
    emit env (Let Binding { variable = x, value = v } b) =
        go (Dhall.Core.OpenLet x v : env) b
    emit env (Annot a _) = go env a
    emit env Bool = return untranslatable
    emit env (BoolLit b) = return (Nix.mkBool b)
    emit env (BoolAnd a b) = do
        a' <- go env a
        b' <- go env b
        return (a' $&& b')
    emit env (BoolOr a b) = do
        a' <- go env a
        b' <- go env b
        return (a' $|| b')
    emit env (BoolEQ a b) = do
        a' <- go env a
        b' <- go env b
        return (a' $== b')
    emit env (BoolNE a b) = do
        a' <- go env a
        b' <- go env b
        return (a' $!= b')
    emit env (BoolIf a b c) = do
        a' <- go env a
        b' <- go env b
        c' <- go env c
        return (Nix.mkIf a' b' c')
    emit env Bytes = return untranslatable
    emit env (BytesLit _) = do
        Left BytesUnsupported
    emit env Natural = return untranslatable
    emit env (NaturalLit n) = return (Nix.mkInt (fromIntegral n))
    emit env NaturalFold = do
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
        return (Nix.letsE [ ("naturalFold", naturalFold) ] "naturalFold")
    emit env NaturalBuild = do
        return
            (   "k"
            ==> (   "k"
                @@  untranslatable
                @@  ("n" ==> ("n" $+ Nix.mkInt 1))
                @@  Nix.mkInt 0
                )
            )
    emit env NaturalIsZero = do
        return ("n" ==> ("n" $== Nix.mkInt 0))
    emit env NaturalEven = do
        return ("n" ==> ("n" $/ Nix.mkInt 2) $* Nix.mkInt 2 $== "n")
    emit env NaturalOdd = do
        return ("n" ==> ("n" $/ Nix.mkInt 2) $* Nix.mkInt 2 $!= "n")
    emit env NaturalShow =
        return "toString"
    emit env NaturalSubtract = do
        return
            (   "x"
            ==> "y"
            ==> Nix.letE "z" ("y" $- "x")
                    (Nix.mkIf ("z" $< Nix.mkInt 0) (Nix.mkInt 0) "z")
            )
    emit env NaturalToInteger =
        return ("n" ==> "n")
    emit env (NaturalPlus a b) = do
        a' <- go env a
        b' <- go env b
        return (a' $+ b')
    emit env (NaturalTimes a b) = do
        a' <- go env a
        b' <- go env b
        return (a' $* b')
    emit env Integer = return untranslatable
    emit env (IntegerLit n) = return (Nix.mkInt n)
    emit env IntegerClamp = do
        return ("x" ==> Nix.mkIf (Nix.mkInt 0 $<= "x") "x" (Nix.mkInt 0))
    emit env IntegerNegate = do
        return ("x" ==> (Nix.mkInt 0 $- "x"))
    emit env IntegerShow = do
        let e0 = "toString" @@ "x"
        return ("x" ==> Nix.mkIf (Nix.mkInt 0 $<= "x") (Nix.mkStr "+" $+ e0) e0)
    emit env IntegerToDouble =
        return ("x" ==> "x")
    emit env Double = return untranslatable
    emit env (DoubleLit (DhallDouble n)) = return (Nix.mkFloat (realToFrac n))
    emit env DoubleShow =
        return "toString"
    emit env Text = return untranslatable
    emit env (TextLit (Chunks abs_ c)) = do
        let process (a, b) = do
                b' <- go env b
                return [Plain a, Antiquoted b']
        abs' <- mapM process abs_

        let chunks = concat abs' ++ [Plain c]
        return (Fix (NStr (DoubleQuoted chunks)))
    emit env (TextAppend a b) = do
        a' <- go env a
        b' <- go env b
        return (a' $+ b')
    emit env TextReplace = do
        let from = Nix.mkList [ "needle" ]

        let to = Nix.mkList [ "replacement" ]

        return
            (   "needle"
            ==> "replacement"
            ==> "haystack"
            ==> ("builtins" @. "replaceStrings" @@ from @@ to @@ "haystack")
            )
    emit env TextShow = do
        let from =
                Nix.mkList
                    [ Nix.mkStr "\""
                    , Nix.mkStr "$"
                    , Nix.mkStr "\\"
                 -- Nix doesn't support \b and \f
                 -- , Nix.mkStr "\b"
                 -- , Nix.mkStr "\f"
                    , Nix.mkStr "\n"
                    , Nix.mkStr "\r"
                    , Nix.mkStr "\t"
                    ]

        let to =
                Nix.mkList
                    [ Nix.mkStr "\\\""
                    , Nix.mkStr "\\u0024"
                    , Nix.mkStr "\\\\"
                 -- , Nix.mkStr "\\b"
                 -- , Nix.mkStr "\\f"
                    , Nix.mkStr "\\n"
                    , Nix.mkStr "\\r"
                    , Nix.mkStr "\\t"
                    ]

        let replaced = "builtins" @. "replaceStrings" @@ from @@ to @@ "t"

        let quoted = Nix.mkStr "\"" $+ replaced $+ Nix.mkStr "\""

        return ("t" ==> quoted)
    emit env Date = return untranslatable
    emit env Time = return untranslatable
    emit env TimeZone = return untranslatable
    emit env List = return ("t" ==> untranslatable)
    emit env (ListAppend a b) = do
        a' <- go env a
        b' <- go env b
        return (a' $++ b')
    emit env (ListLit _ bs) = do
        bs' <- mapM (go env) (toList bs)
        return (Nix.mkList bs')
    emit env ListBuild = do
        return
            (   "t"
            ==> "k"
            ==> (   "k"
                @@  untranslatable
                @@  ("x" ==> "xs" ==> (Nix.mkList ["x"] $++ "xs"))
                @@  Nix.mkList []
                )
            )
    emit env ListFold = do
        return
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
    emit env ListLength = return ("t" ==> "builtins.length")
    emit env ListHead = do
        return
            (   "t"
            ==> "xs"
            ==> Nix.mkIf ("xs" $== Nix.mkList [])
                    Nix.mkNull
                    ("builtins.head" @@ "xs")
            )
    emit env ListLast = do
        return
            (   "t"
            ==> "xs"
            ==> Nix.mkIf ("xs" $== Nix.mkList [])
                    Nix.mkNull
                    (   "builtins.elemAt"
                    @@ "xs"
                    @@ (("builtins.length" @@ "xs") $- Nix.mkInt 1)
                    )
            )
    emit env ListIndexed = do
        return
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
    emit env ListReverse = do
        return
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
    emit env Optional = return ("t" ==> untranslatable)
    emit env (Some a) = go env a
    emit env None = return ("t" ==> Nix.mkNull)
    emit env t
        | Just text <- Dhall.Pretty.temporalToText t = do
            go env (Dhall.Core.TextLit (Dhall.Core.Chunks [] text))
    -- The next three cases are not necessary, because they are handled by the
    -- previous case
    emit env DateLiteral{} = undefined
    emit env TimeLiteral{} = undefined
    emit env TimeZoneLiteral{} = undefined
    -- We currently model `Date`/`Time`/`TimeZone` literals as strings in Nix,
    -- so the corresponding show functions are the identity function
    emit env DateShow =
        return ("date" ==> "date")
    emit env TimeShow =
        return ("time" ==> "time")
    emit env TimeZoneShow =
        return ("timeZone" ==> "timeZone")
    emit env (Record _) = return untranslatable
    emit env (RecordLit a) = do
        a' <- traverse (go env . Dhall.Core.recordFieldValue) a
        return (nixAttrs (Dhall.Map.toList a'))
      where
        -- nonrecursive attrset that uses correctly quoted keys
        -- see https://github.com/dhall-lang/dhall-haskell/issues/2414
        nixAttrs pairs =
          Fix $ NSet NonRecursive $
          (\(key, val) -> NamedVar ((mkDoubleQuotedIfNecessary (VarName key)) :| []) val Nix.nullPos)
          <$> pairs
    emit env (Union _) = return untranslatable
    emit env (Combine _ _ a b) = do
        a' <- go env a
        b' <- go env b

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
    emit env (CombineTypes _ _ _) = return untranslatable
    emit env (Merge handlers union0 _) = do
        -- `Optional` is encoded as `null` / an unwrapped payload, whereas
        -- unions are Church-encoded functions.  Handler names alone cannot
        -- distinguish `Optional` from a union whose alternatives are also
        -- named `None` / `Some`, so `annotateMergeScrutinees` records the
        -- scrutinee type in an `Annot` wrapper before we get here.
        let (union, mTy) = peelScrutineeType union0
        case fmap (dropAnnot . Dhall.Core.normalize) mTy of
            Just (App Optional _) ->
                translateOptionalMerge handlers union
            Just (Union _) ->
                translateUnionMerge handlers union
            _ ->
                -- Fallback for an unexpected missing annotation: prefer
                -- constructor shape, then the historical union encoding.
                case dropAnnot union of
                    Some x -> do
                        handlers' <- go env handlers
                        x' <- go env x
                        return ((handlers' @. "Some") @@ x')
                    App None _ -> do
                        handlers' <- go env handlers
                        return (handlers' @. "None")
                    _ ->
                        translateUnionMerge handlers union
      where
        translateUnionMerge hs u = do
            hs' <- go env hs
            u' <- go env u
            return (u' @@ hs')

        translateOptionalMerge hs u =
            case dropAnnot u of
                Some x -> do
                    hs' <- go env hs
                    x' <- go env x
                    return ((hs' @. "Some") @@ x')
                App None _ -> do
                    hs' <- go env hs
                    return (hs' @. "None")
                _ ->
                    case dropAnnot hs of
                        RecordLit fields
                            | Just none <- Dhall.Core.recordFieldValue <$> Dhall.Map.lookup "None" fields
                            , Just some <- Dhall.Core.recordFieldValue <$> Dhall.Map.lookup "Some" fields
                            , Dhall.Map.size fields == 2 -> do
                                none' <- go env none
                                some' <- go env some
                                u' <- go env u
                                return (nixOptionalMerge none' some' u')
                        _ -> do
                            hs' <- go env hs
                            u' <- go env u
                            return (nixOptionalMerge (hs' @. "None") (hs' @. "Some") u')
    emit env (ToMap a _) = do
        a' <- go env a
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
    emit env (ShowConstructor _) = do
        Left CannotShowConstructor
    emit env (Prefer _ _ b c) = do
        b' <- go env b
        c' <- go env c
        return (b' $// c')
    emit env (RecordCompletion a b) =
        go env (Annot (Prefer mempty PreferFromCompletion (Field a def) b) (Field a typ))
      where
        def = Dhall.Core.makeFieldSelection "default"
        typ = Dhall.Core.makeFieldSelection "Type"
    emit env (Field base (Dhall.Core.fieldSelectionLabel -> k))
        | Union kts <- snd (Dhall.Core.exposeLets env base) =
        case Dhall.Map.lookup k kts of
            -- If the selected alternative has an associated payload, then we
            -- need introduce the partial application through an extra abstraction
            -- (here "x").
            --
            -- This translates `< Foo : T >.Foo` to `x: { Foo }: Foo x`
            Just (Just _) -> return ("x" ==> (unionChoice (VarName k) (Just "x")))
            _ -> return (unionChoice (VarName k) Nothing)
    emit env (Field a (Dhall.Core.fieldSelectionLabel -> b)) = do
        a' <- go env a
        return (Fix (Nix.NSelect Nothing a' (mkDoubleQuotedIfNecessary (VarName b) :| [])))
    emit env (Project a (Left b)) = do
        a' <- go env a
        return (Nix.mkNonRecSet [ Nix.inheritFrom a' (fmap VarName b) ])
    emit env (Project _ (Right _)) =
        Left CannotProjectByType
    emit env (Assert _) =
        return untranslatable
    emit env (Equivalent _ _ _) =
        return untranslatable
    emit env (With a (WithLabel k :| []) b) = do
        a' <- go env a
        b' <- go env b

        return (a' $// Nix.attrsE [(k, b')])
    emit env (With a (WithLabel k :| k' : ks) b) = do
        a' <- go env a
        b' <- go env (With (Field "_" (FieldSelection Nothing k Nothing)) (k' :| ks) (Dhall.Core.shift 1 "_" b))

        return (Nix.letE "_" a' ("_" $// Nix.attrsE [(k, b')]))
    emit env (With a (WithQuestion :| []) b) = do
        a' <- go env a
        b' <- go env b
        return (Nix.mkIf (a' $== Nix.mkNull) Nix.mkNull b')
    emit env (With a (WithQuestion :| k : ks) b) = do
        a' <- go env a
        b' <- go env (With "_" (k :| ks) (Dhall.Core.shift 1 "_" b))
        return (Nix.letE "_" a' (Nix.mkIf (a' $== Nix.mkNull) Nix.mkNull b'))
    emit env (ImportAlt a _) = go env a
    emit env (Note _ b) = go env b
    emit env (Embed x) = absurd x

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
Right b2:
  (b2 "a word" "another word").a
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
