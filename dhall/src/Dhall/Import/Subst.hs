{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE ScopedTypeVariables #-}

{-# OPTIONS_GHC -Wall #-}

-- | Status substitutions, import grafting, and the starting typing context.
module Dhall.Import.Subst
    ( applyStatusSubstitutions
    , applyAnnotatedSubstitutions
    , exprHasImportAlt
    , graftDenotedImports
    , startingTypingContext
    ) where

import Control.Applicative        (Alternative (..))
import Control.Monad              (foldM, when)
import Control.Monad.Trans.Class  (lift)
import Control.Monad.Trans.State.Strict (StateT)
import Data.Void                  (Void)
import Dhall.Import.Chain         (chainImportQuietly)
import Dhall.Import.Types
    ( Chained
    , ImportSemantics (..)
    , Status (..)
    )
import Dhall.Parser               (Src)
import Dhall.Syntax               (Expr (..), Import)
import Dhall.TypeCheck            (TypeError)
import Unsafe.Coerce              (unsafeCoerce)

import qualified Control.Monad.State.Strict       as State
import qualified Control.Monad.Trans.Maybe        as Maybe
import qualified Dhall.Context
import qualified Dhall.Core                       as Core
import qualified Dhall.Map
import qualified Dhall.Substitution
import qualified Dhall.Syntax                     as Syntax
import qualified Dhall.TypeCheck
import Lens.Micro                                 (toListOf)

-- | Apply 'Status' substitutions, resolving the map at most once per run.
--
--   Public 'Dhall.Substitution.substitute' re-resolves on every call. That
--   dominated as-code loads with a large Haskell-API map (once per imported
--   file). The raw map is fixed for the run, so we cache
--   'Dhall.Substitution.ResolvedSubstitutions' on 'Status'.
applyStatusSubstitutions
    :: Expr Src a -> StateT Status IO (Expr Src a)
applyStatusSubstitutions =
    applySubstitutions True

-- | As 'applyStatusSubstitutions', but keep source spans on substitution
--   values.  The compositional checker uses this to rebuild a type error.
--   Does not replace the denoted cache that successful checks use.
applyAnnotatedSubstitutions
    :: Expr Src a -> StateT Status IO (Expr Src a)
applyAnnotatedSubstitutions =
    applySubstitutions False

applySubstitutions
    :: Bool -> Expr Src a -> StateT Status IO (Expr Src a)
applySubstitutions denote expression = do
    Status { _substitutions, _resolvedSubstitutions } <- State.get

    resolved <- case _resolvedSubstitutions of
        Just cached
            | denote ->
                return cached
        _ -> do
            let raw
                    | denote =
                        fmap Core.denote _substitutions
                    | otherwise =
                        _substitutions
                cached =
                    Dhall.Substitution.resolveSubstitutions raw

            when denote $
                State.modify'
                    (\s -> s { _resolvedSubstitutions = Just cached })

            return cached

    -- Substitution values are import-free.  'substituteMany' does not inspect
    -- an 'Embed' payload, so a twin can be coerced for the walk and back.
    let substituted =
            Dhall.Substitution.substituteMany
                resolved
                (unsafeCoerce expression :: Expr Src Void)
    return (unsafeCoerce substituted)

-- | 'True' when the expression still contains a @?@.
exprHasImportAlt :: Expr s a -> Bool
exprHasImportAlt expression =
    case Core.shallowDenote expression of
        ImportAlt _ _ ->
            True
        other ->
            any exprHasImportAlt (toListOf Syntax.subExpressions other)

startingTypingContext
    :: Dhall.Context.Context (Expr Src Void)
    -> Either (TypeError Src Void) (Dhall.TypeCheck.TypingContext Src)
startingTypingContext context =
    foldM
        (\ctx (name, typ) -> Dhall.TypeCheck.extendBinder name typ ctx)
        Dhall.TypeCheck.emptyTypingContext
        (reverse (Dhall.Context.toList context))

-- | Replace each import with that import's denoted semantics.
--
--   Fails when a child was not loaded, or when a @?@ is still present.
--   Unused alternatives must already have been dropped: grafting both arms
--   would succeed whenever those imports happened to be cached, and the
--   result would still look unresolved.  A type error that still mentions
--   such an import is discarded, and the caller type-checks the inlined
--   tree instead.  Child identities come from resolution aliases, so
--   grafting does not chain imports or evaluate headers.
graftDenotedImports
    :: Chained
    -> Expr s Import
    -> Maybe.MaybeT (StateT Status IO) (Expr s Void)
graftDenotedImports parent expression =
    case Core.shallowDenote expression of
        ImportAlt _ _ ->
            empty
        _ ->
            Syntax.subExpressionsWith replace (graftDenotedImports parent) expression
  where
    replace imp = do
        child <- lift (chainImportQuietly parent imp)
        Status { _cache } <- lift State.get
        case Dhall.Map.lookup child _cache of
            Nothing ->
                empty
            Just sem ->
                return (Core.renote (importSemantics sem))
