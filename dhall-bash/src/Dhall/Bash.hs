{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE OverloadedStrings  #-}
{-# LANGUAGE QuasiQuotes        #-}
{-# LANGUAGE ViewPatterns       #-}

{-| This library exports two utilities for compiling Dhall expressions to Bash:

    * `dhallToExpression`, which emits a Bash expression (i.e. a valid
      right-hand side for an assignment)

    * `dhallToStatement`, which emits a Bash @declare@ or @unset@ statement
      suitable for use with `eval`

    `dhallToExpression` only supports the conversion of primitive values, such
    as:

    * @Bool@ - which translates to a string that is either @"true"@ or @"false"@
    * @Natural@ - which translates to a Bash integer
    * @Integer@ - which translates to a Bash integer
    * @Text@ - which translates to a Bash string (properly escaped if necessary)

    The @dhall-to-bash@ executable by default tries to compile Dhall expressions
    to Bash expressions using the `dhallToExpression` function.  For example:

> $ dhall-to-bash <<< 'True'
> true
> $ dhall-to-bash <<< 'False'
> false
> $ dhall-to-bash <<< '1'
> 1
> $ dhall-to-bash <<< '+1'
> 1
> $ dhall-to-bash <<< '"ABC"'
> ABC
> $ dhall-to-bash <<< '" X "'
> $' X '
> $ dhall-to-bash <<< 'Natural/even +100'
> true

    The output of `dhallToExpression` is a valid Bash expression that can be
    embedded anywhere Bash expressions are valid, such as the right-hand side of
    an assignment statement:

> $ FOO=$(dhall-to-bash <<< 'List/length Natural [1, 2, 3]')
> $ echo "${FOO}"
> 3

    `dhallToStatement` supports a wider range of expressions by also adding
    support for:

    * @Optional@ - which translates to a variable which is either set or unset
    * @List@ - which translates to a Bash array
    * records - which translate to Bash associative arrays

    The @dhall-to-bash@ executable can emit a statement instead of an expression
    if you add the @--declare@ flag specifying which variable to set or unset.
    For example:

> $ dhall-to-bash --declare FOO <<< 'None Natural'
> unset FOO
> $ dhall-to-bash --declare FOO <<< 'Some 1'
> declare -r -i FOO=1
> $ dhall-to-bash --declare FOO <<< 'Some (Some 1)'
> declare -r -i FOO=1
> $ dhall-to-bash --declare FOO <<< 'Some (None Natural)'
> unset FOO
> $ dhall-to-bash --declare FOO <<< '[1, 2, 3]'
> declare -r -a FOO=(1 2 3)
> $ dhall-to-bash --declare FOO <<< '{ bar = 1, baz = True }'
> declare -r -A FOO=([bar]=1 [baz]=true)

    The output of `dhallToExpression` is either a @declare@ or @unset@ Bash
    statement that you can pass to @eval@:

> $ eval $(dhall-to-bash --declare FOO <<< '{ bar = 1, baz = True }')
> $ echo "${FOO[bar]}"
> 1
> $ echo "${FOO[baz]}"
> true

    @dhall-to-bash@ declares variables read-only (i.e. @-r@) to prevent you from
    accidentally overwriting, deleting or mutating variables:

> $ eval $(dist/build/dhall-to-bash/dhall-to-bash --declare BAR <<< '1')
> $ echo "${BAR"}
> 1
> $ unset BAR
> bash: unset: BAR: cannot unset: readonly variable
> $ eval $(dist/build/dhall-to-bash/dhall-to-bash --declare BAR <<< '2')
> bash: declare: BAR: readonly variable

-}

module Dhall.Bash (
    -- * Dhall to Bash
      dhallToExpression
    , dhallToStatement

    -- * Exceptions
    , ExpressionError(..)
    , StatementError(..)
    ) where

import Control.Exception (Exception)
import Data.Bifunctor    (first)
import Data.ByteString
import Data.Typeable     (Typeable)
import Data.Void         (Void, absurd)
import Dhall.Core        (Chunks (..), Expr (..))

import qualified Data.Foldable
import qualified Data.Text
import qualified Data.Text.Encoding
import qualified Dhall.Core
import qualified Dhall.Map
import qualified Dhall.Pretty
import qualified NeatInterpolation
import qualified Text.ShellEscape

_ERROR :: Data.Text.Text
_ERROR = "\ESC[1;31mError\ESC[0m"

{-| This is the exception type for errors that might arise when translating
    Dhall expressions to Bash statements

    Because the majority of Dhall language features do not easily translate to
    Bash this just returns the expression that failed
-}
data StatementError
    = UnsupportedStatement (Expr Void Void)
    | UnsupportedSubexpression (Expr Void Void)
    deriving (Typeable)

instance Show StatementError where
    show (UnsupportedStatement e) =
        Data.Text.unpack [NeatInterpolation.text|
$_ERROR: Cannot translate to a Bash statement

Explanation: Only primitive values, records, ❰List❱s, and ❰Optional❱ values can
be translated from Dhall to a Bash statement

The following Dhall expression could not be translated to a Bash statement:

↳ $txt
|]
      where
        txt = Dhall.Core.pretty e

    show (UnsupportedSubexpression e) =
        -- Carefully note: No tip suggesting `--declare` since it won't work
        -- here (and the user is already using `--declare`)
        Data.Text.unpack [NeatInterpolation.text|
$_ERROR: Cannot translate to a Bash expression

Explanation: Only primitive values can be translated from Dhall to a Bash
expression

The following Dhall expression could not be translated to a Bash expression:

↳ $txt
|]
      where
        txt = Dhall.Core.pretty e

instance Exception StatementError

{-| This is the exception type for errors that might arise when translating
    Dhall expressions to Bash expressions

    Because the majority of Dhall language features do not easily translate to
    Bash this just returns the expression that failed
-}
data ExpressionError = UnsupportedExpression (Expr Void Void) deriving (Typeable)

instance Show ExpressionError where
    show (UnsupportedExpression e) =
        Data.Text.unpack [NeatInterpolation.text|
$_ERROR: Cannot translate to a Bash expression

Explanation: Only primitive values can be translated from Dhall to a Bash
expression

The following Dhall expression could not be translated to a Bash expression:

↳ $txt$tip
|]
      where
        txt = Dhall.Core.pretty e

        tip = case e of
            Some _ -> "\n\n" <> [NeatInterpolation.text|
Tip: You can convert an ❰Optional❱ value to a Bash statement using the --declare
flag
|]
            ListLit _ _ -> "\n\n" <> [NeatInterpolation.text|
Tip: You can convert a ❰List❱ to a Bash statement using the --declare flag
|]
            RecordLit _ -> "\n\n" <> [NeatInterpolation.text|
Tip: You can convert a record to a Bash statement using the --declare flag
|]
            _ -> ""

instance Exception ExpressionError

{-| Compile a Dhall expression to a Bash statement that @declare@s or @unset@s a
    a variable of your choice

    This only supports:

    * @Bool@s
    * @Natural@s
    * @Integer@s
    * @Text@s
    * @Optional@s
    * @List@s
    * records
 -}
dhallToStatement
    :: Expr s Void
    -- ^ Dhall expression to compile
    -> ByteString
    -- ^ Variable to @declare@ or @unset@
    -> Either StatementError ByteString
    -- ^ Bash statement or compile failure
dhallToStatement expr0 var0 = go [] (Dhall.Core.normalize expr0)
  where
    var = Text.ShellEscape.bytes (Text.ShellEscape.bash var0)

    adapt (UnsupportedExpression e) = UnsupportedSubexpression e

    go env e0 =
        let (env', e) = Dhall.Core.exposeLets env e0
        in emit env' e

    emit env (BoolLit a) =
        go env (TextLit (if a then "true" else "false"))
    emit env (NaturalLit a) =
        go env (IntegerLit (fromIntegral a))
    emit env (IntegerLit a) = do
        e <- first adapt (expressionBytes env (IntegerLit a))
        let bytes = "declare -r -i " <> var <> "=" <> e
        return bytes
    emit env (TextLit a) = do
        e <- first adapt (expressionBytes env (TextLit a))
        let bytes = "declare -r " <> var <> "=" <> e
        return bytes
    emit env (ListLit _ bs) = do
        bs' <- first adapt (mapM (expressionBytes env) (Data.Foldable.toList bs))
        let bytes
                =   "declare -r -a "
                <>  var
                <>  "=("
                <>  Data.ByteString.intercalate " " (Data.Foldable.toList bs')
                <>  ")"
        return bytes
    emit env (Some b) = go env b
    emit env (App None _) = return ("unset " <> var)
    emit env e
        | Just text <- Dhall.Pretty.temporalToText e =
            go env (TextLit (Chunks [] text))
    emit env (RecordLit a) = do
        let process (k, v) = do
                v' <- expressionBytes env v
                let bytes = Data.Text.Encoding.encodeUtf8 k
                let k'    = Text.ShellEscape.bytes (Text.ShellEscape.bash bytes)
                return ("[" <> k' <> "]=" <> v')
        kvs' <- first adapt (traverse process (Dhall.Map.toList $ Dhall.Core.recordFieldValue <$> a))
        let bytes
                =   "declare -r -A "
                <>  var
                <>  "=("
                <>  Data.ByteString.intercalate " " kvs'
                <>  ")"
        return bytes
    emit env (Field base k)
        | Union m <- snd (Dhall.Core.exposeLets env base) = do
        e <- first adapt (expressionBytes env (Field (Union m) k))
        let bytes = "declare -r " <> var <> "=" <> e
        return bytes
    emit env (Embed   x) =
        absurd x
    emit env (Note  _ e) =
        go env e

    -- Use an exhaustive pattern match here so that we don't forget to handle
    -- new constructors added to the API
    emit env e@(Const            {}) = Left (UnsupportedStatement e)
    emit env e@(Var              {}) = Left (UnsupportedStatement e)
    emit env e@(Lam              {}) = Left (UnsupportedStatement e)
    emit env e@(Pi               {}) = Left (UnsupportedStatement e)
    emit env e@(App              {}) = Left (UnsupportedStatement e)
    emit env e@(Let              {}) = Left (UnsupportedStatement e)
    emit env e@(Annot            {}) = Left (UnsupportedStatement e)
    emit env e@(Bool             {}) = Left (UnsupportedStatement e)
    emit env e@(BoolAnd          {}) = Left (UnsupportedStatement e)
    emit env e@(BoolOr           {}) = Left (UnsupportedStatement e)
    emit env e@(BoolEQ           {}) = Left (UnsupportedStatement e)
    emit env e@(BoolNE           {}) = Left (UnsupportedStatement e)
    emit env e@(BoolIf           {}) = Left (UnsupportedStatement e)
    emit env e@(Bytes              ) = Left (UnsupportedStatement e)
    emit env e@(BytesLit         {}) = Left (UnsupportedStatement e)
    emit env e@(Natural            ) = Left (UnsupportedStatement e)
    emit env e@(NaturalFold        ) = Left (UnsupportedStatement e)
    emit env e@(NaturalBuild       ) = Left (UnsupportedStatement e)
    emit env e@(NaturalIsZero      ) = Left (UnsupportedStatement e)
    emit env e@(NaturalEven        ) = Left (UnsupportedStatement e)
    emit env e@(NaturalOdd         ) = Left (UnsupportedStatement e)
    emit env e@(NaturalToInteger   ) = Left (UnsupportedStatement e)
    emit env e@(NaturalShow        ) = Left (UnsupportedStatement e)
    emit env e@(NaturalSubtract    ) = Left (UnsupportedStatement e)
    emit env e@(NaturalPlus      {}) = Left (UnsupportedStatement e)
    emit env e@(NaturalTimes     {}) = Left (UnsupportedStatement e)
    emit env e@(Integer            ) = Left (UnsupportedStatement e)
    emit env e@(IntegerClamp       ) = Left (UnsupportedStatement e)
    emit env e@(IntegerNegate      ) = Left (UnsupportedStatement e)
    emit env e@(IntegerShow        ) = Left (UnsupportedStatement e)
    emit env e@(IntegerToDouble    ) = Left (UnsupportedStatement e)
    emit env e@(Double             ) = Left (UnsupportedStatement e)
    emit env e@(DoubleLit        {}) = Left (UnsupportedStatement e)
    emit env e@(DoubleShow         ) = Left (UnsupportedStatement e)
    emit env e@(Text               ) = Left (UnsupportedStatement e)
    emit env e@(TextAppend       {}) = Left (UnsupportedStatement e)
    emit env e@(TextReplace      {}) = Left (UnsupportedStatement e)
    emit env e@(TextShow         {}) = Left (UnsupportedStatement e)
    emit env e@(Date               ) = Left (UnsupportedStatement e)
    emit env e@(DateLiteral      {}) = Left (UnsupportedStatement e)
    emit env e@(DateShow           ) = Left (UnsupportedStatement e)
    emit env e@(Time               ) = Left (UnsupportedStatement e)
    emit env e@(TimeLiteral      {}) = Left (UnsupportedStatement e)
    emit env e@(TimeShow           ) = Left (UnsupportedStatement e)
    emit env e@(TimeZone           ) = Left (UnsupportedStatement e)
    emit env e@(TimeZoneLiteral  {}) = Left (UnsupportedStatement e)
    emit env e@(TimeZoneShow       ) = Left (UnsupportedStatement e)
    emit env e@(List               ) = Left (UnsupportedStatement e)
    emit env e@(ListAppend       {}) = Left (UnsupportedStatement e)
    emit env e@(ListBuild          ) = Left (UnsupportedStatement e)
    emit env e@(ListFold           ) = Left (UnsupportedStatement e)
    emit env e@(ListLength         ) = Left (UnsupportedStatement e)
    emit env e@(ListHead           ) = Left (UnsupportedStatement e)
    emit env e@(ListLast           ) = Left (UnsupportedStatement e)
    emit env e@(ListIndexed        ) = Left (UnsupportedStatement e)
    emit env e@(ListReverse        ) = Left (UnsupportedStatement e)
    emit env e@(Optional           ) = Left (UnsupportedStatement e)
    emit env e@(None               ) = Left (UnsupportedStatement e)
    emit env e@(Record           {}) = Left (UnsupportedStatement e)
    emit env e@(Union            {}) = Left (UnsupportedStatement e)
    emit env e@(Combine          {}) = Left (UnsupportedStatement e)
    emit env e@(CombineTypes     {}) = Left (UnsupportedStatement e)
    emit env e@(Prefer           {}) = Left (UnsupportedStatement e)
    emit env e@(RecordCompletion {}) = Left (UnsupportedStatement e)
    emit env e@(Merge            {}) = Left (UnsupportedStatement e)
    emit env e@(ToMap            {}) = Left (UnsupportedStatement e)
    emit env e@(ShowConstructor  {}) = Left (UnsupportedStatement e)
    emit env e@(Field            {}) = Left (UnsupportedStatement e)
    emit env e@(Project          {}) = Left (UnsupportedStatement e)
    emit env e@(Assert           {}) = Left (UnsupportedStatement e)
    emit env e@(Equivalent       {}) = Left (UnsupportedStatement e)
    emit env e@(With             {}) = Left (UnsupportedStatement e)
    emit env e@(ImportAlt        {}) = Left (UnsupportedStatement e)

{-| Compile a Dhall expression to a Bash expression

    This only supports:

    * @Bool@s
    * @Natural@s
    * @Integer@s
    * @Text@s
 -}
dhallToExpression
    :: Expr s Void
    -- ^ Dhall expression to compile
    -> Either ExpressionError ByteString
    -- ^ Bash expression or compile failure
dhallToExpression expr0 =
    expressionBytes [] (Dhall.Core.normalize expr0)

-- | Bash expression for a normalized value, unfolding @let@s as it walks.
expressionBytes
    :: [Dhall.Core.OpenBinding s Void]
    -> Expr s Void
    -> Either ExpressionError ByteString
expressionBytes env0 e0 =
    let (env, e) = Dhall.Core.exposeLets env0 e0
    in case e of
        BoolLit a ->
            expressionBytes env (TextLit (if a then "true" else "false"))
        NaturalLit a ->
            expressionBytes env (IntegerLit (fromIntegral a))
        IntegerLit a ->
            expressionBytes env (TextLit (Chunks [] (Data.Text.pack (show a))))
        TextLit (Chunks [] a) -> do
            let bytes = Data.Text.Encoding.encodeUtf8 a
            return (Text.ShellEscape.bytes (Text.ShellEscape.bash bytes))
        Field base (Dhall.Core.fieldSelectionLabel -> k)
            | Union m <- snd (Dhall.Core.exposeLets env base) ->
            case Dhall.Map.lookup k m of
                Just Nothing ->
                    expressionBytes env (TextLit (Chunks [] k))
                _ -> Left (UnsupportedExpression (Dhall.Core.denote e0))
        e'
            | Just text <- Dhall.Pretty.temporalToText e' ->
                expressionBytes env (TextLit (Chunks [] text))
        _ -> Left (UnsupportedExpression (Dhall.Core.denote e0))
