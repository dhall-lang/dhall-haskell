-- | Reuse of typing contexts for top-level @let@ bindings that an edit did not
--   change.
module Dhall.LSP.Backend.Prefix
    ( BindingKey
    , bindingKeys
    , reusablePrefix
    , resumeTypingContext
    , singleCodeImport
    , topLets
    ) where

import Data.Foldable (toList)
import Data.Text     (Text)

import Dhall.Core
    ( Expr (..)
    , Import
    )
import Dhall.Crypto    (SHA256Digest)
import Dhall.Parser    (Src (..))
import Dhall.TypeCheck (TypingContext, emptyTypingContext)

import qualified Dhall.Core as Core

-- | Top-level @let@ bindings and the remaining expression.
topLets
    :: Expr Src a
    -> ([(Text, Maybe (Maybe Src, Expr Src a), Expr Src a)], Expr Src a)
topLets (Note _ expr) = topLets expr
topLets (Core.Let Core.Binding { Core.variable = name, Core.annotation = ann, Core.value = value } expr) =
    let (binds, rest) = topLets expr
    in ((name, ann, value) : binds, rest)
topLets expr = ([], expr)

-- | Everything a top-level binding was type-checked from, apart from the
--   bindings before it: its source text and the contents of its imports.
data BindingKey = BindingKey
    { _keyName :: Text
    , _keyAnnotation :: Maybe Text
    , _keyValue :: Text
    , _keyImports :: [SHA256Digest]
    } deriving (Eq, Show)

-- | One key for each top-level binding of a parsed file.  'Nothing' when the
--   contents of an import the binding names are not known, so nothing typed
--   from that binding can be reused.
bindingKeys
    :: (Import -> Maybe SHA256Digest) -> Expr Src Import -> [Maybe BindingKey]
bindingKeys digestOf expr =
    [ BindingKey name
        <$> traverse (sourceOf . snd) annotation
        <*> sourceOf value
        <*> traverse digestOf (foldMap (toList . snd) annotation ++ toList value)
    | (name, annotation, value) <- fst (topLets expr)
    ]
  where
    sourceOf (Note src _) = Just (srcText src)
    sourceOf _ = Nothing

-- | The leading entries of the previous analysis whose bindings are unchanged.
--   A context depends on every binding before it, so the first change ends the
--   prefix.
reusablePrefix
    :: [(BindingKey, TypingContext Src)]
    -> [Maybe BindingKey]
    -> [(BindingKey, TypingContext Src)]
reusablePrefix previous current =
    map fst (takeWhile unchanged (zip previous current))
  where
    unchanged ((old, _), new) = Just old == new

-- | Typing context after the longest unchanged top-level @let@ prefix.
resumeTypingContext
    :: [(BindingKey, TypingContext Src)]
    -> [Maybe BindingKey]
    -> TypingContext Src
resumeTypingContext previous current =
    case reverse (reusablePrefix previous current) of
        (_, context) : _ -> context
        [] -> emptyTypingContext

-- | A binding value that is only a code import (modulo source notes).
singleCodeImport :: Expr Src Import -> Maybe Import
singleCodeImport (Note _ child) = singleCodeImport child
singleCodeImport (Embed imp) = Just imp
singleCodeImport _ = Nothing
