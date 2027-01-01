{-| Renaming a binder or record field without changing what a file means.

    A rename of a variable rewrites the binder and every variable whose name or
    de Bruijn index changes as a result.  That includes other variables: after
    renaming @y@ to @x@ in @let x = 1 let y = 2 in x@, the use of the outer @x@
    has to become @x\@1@.  The result is parsed again, and the edit is refused
    if it no longer means what the original did.
-}
module Dhall.LSP.Backend.Rename
    ( renameEdits
    ) where

import Control.Lens      (toListOf, universeOf)
import Data.List         (elemIndex, sortOn)
import Data.Ord          (Down (..))
import Data.Text         (Text)
import Dhall.Core
    ( Binding (..)
    , Expr (..)
    , FieldSelection (..)
    , FunctionBinding (..)
    , Import
    , RecordField (..)
    , Var (..)
    , WithComponent (..)
    )
import Dhall.Parser      (ParserImplementation, Src (..))
import Dhall.Scope
    ( NameDecl (..)
    , ScopeFragment (..)
    , ScopeKind (..)
    , forallNameSrc
    , makeSrcForLabel
    , scopeFragments
    )
import Text.Megaparsec   (SourcePos)

import Dhall.LSP.Backend.Dhall       (parse)
import Dhall.LSP.Backend.Diagnostics
    ( Range (..)
    , exactRangeFromDhall
    , positionToOffset
    )

import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Set           as Set
import qualified Data.Text          as Text
import qualified Dhall.Core         as Core
import qualified Dhall.Map

-- | Replacement text for a span of the document.
type Edit = (Src, Text)

-- | The edits that rename the binder or record field declared by
--   @declaration@, or why they would change the meaning of the file.
renameEdits
    :: ParserImplementation
    -> Text
    -- ^ The document
    -> NameDecl
    -> Text
    -- ^ The new name
    -> Either Text [(Range, Text)]
renameEdits backend document declaration@(NameDecl declared oldName _) requested = do
    let newName = unquote requested

    if Text.null newName
        then Left "The new name is empty."
        else return ()

    original <- reparse document

    let target = srcStart declared
    let isVariable = target `elem` map srcStart (variableBinders original)

    edits <-
        if isVariable
            then
                maybe (Left cannotRewrite) Right
                    (variableEdits target newName original)
            else fieldEdits declaration newName original

    let ranged = [ (exactRangeFromDhall document src, text) | (src, text) <- edits ]

    renamed <- reparse (applyEdits document ranged)

    let meaningKept
            | isVariable = canonical renamed == canonical original
            | otherwise =
                    shape (expandPuns renamed) == shape (expandPuns original)
                &&  fieldCounts renamed == fieldCounts original
                &&  not (unsafeFieldRename oldName newName original)

    if meaningKept
        then return ranged
        else Left
            (   "Renaming " <> oldName <> " to " <> newName
            <>  " would change what other names refer to."
            )
  where
    reparse text =
        case parse backend text of
            Right expr -> Right expr
            Left _ -> Left "The file would not parse, so nothing was renamed."

    cannotRewrite = "A use of this name cannot be rewritten."

    canonical :: Expr Src Import -> Expr () Import
    canonical = Core.alphaNormalize . Core.denote

-- | Accept a name typed with backticks.
unquote :: Text -> Text
unquote name =
    case Text.stripPrefix "`" name >>= Text.stripSuffix "`" of
        Just inner -> inner
        Nothing -> name

variableToken :: Var -> Text
variableToken v = Core.pretty (Var v :: Expr Src Import)

label :: Text -> Text
label name = variableToken (V name 0)

applyEdits :: Text -> [(Range, Text)] -> Text
applyEdits document edits =
    foldl apply document (sortOn (Down . fst) offsets)
  where
    offsets =
        [ ((positionToOffset document from, positionToOffset document to), new)
        | (Range from to, new) <- edits
        ]

    apply text ((from, to), new) =
        Text.take from text <> new <> Text.drop to text

-- | The name spans of @let@, lambda and @forall@ binders.
variableBinders :: Expr Src Import -> [Src]
variableBinders = concatMap binder . universeOf Core.subExpressions
  where
    binder (Let (Binding (Just s0) name (Just s1) _ _ _) _) =
        [makeSrcForLabel (srcEnd s0) (srcStart s1) name]
    binder (Lam _ (FunctionBinding (Just s0) name (Just s1) _ _) _) =
        [makeSrcForLabel (srcEnd s0) (srcStart s1) name]
    binder (Note src Pi{}) =
        foldMap pure (forallNameSrc src)
    binder _ =
        []

-- | The binders in scope, innermost first, with each name before and after
--   the rename.
type Scope = [(Text, Text)]

-- | What a variable has to say to keep referring to the same thing.
renamedVar :: Scope -> Var -> Var
renamedVar scope (V name index) =
    case drop index bindersOfName of
        (position, new) : _ ->
            V new (countNew new (take position scope))
        [] ->
            -- Free: skip the binders that now carry this name instead.
            V name (index - length bindersOfName + countNew name scope)
  where
    bindersOfName =
        [ (position, new)
        | (position, (old, new)) <- zip [0 :: Int ..] scope
        , old == name
        ]

    countNew wanted = length . filter ((== wanted) . snd)

-- | 'Nothing' if a variable that has to change has no source span.
variableEdits
    :: SourcePos -> Text -> Expr Src Import -> Maybe [Edit]
variableEdits target newName = walk []
  where
    walk :: Scope -> Expr Src Import -> Maybe [Edit]
    walk scope (Note src (Var v)) =
        Just [ (src, variableToken v') | let v' = renamedVar scope v, v' /= v ]
    walk scope (Note src (Pi _ name domain codomain))
        | Just nameSrc <- forallNameSrc src =
            (<>) <$> walk scope domain <*> bind scope nameSrc name codomain
    walk scope (Note _ expr) =
        walk scope expr
    walk scope (Var v)
        | renamedVar scope v == v = Just []
        | otherwise = Nothing
    walk scope (Let (Binding (Just s0) name (Just s1) annotation _ value) body) = do
        let nameSrc = makeSrcForLabel (srcEnd s0) (srcStart s1) name
        inAnnotation <- concat <$> traverse (walk scope . snd) annotation
        inValue <- walk scope value
        inBody <- bind scope nameSrc name body
        return (inAnnotation <> inValue <> inBody)
    walk scope (Lam _ (FunctionBinding (Just s0) name (Just s1) _ domain) body) = do
        let nameSrc = makeSrcForLabel (srcEnd s0) (srcStart s1) name
        (<>) <$> walk scope domain <*> bind scope nameSrc name body
    walk scope (Pi _ name domain codomain) =
        (<>) <$> walk scope domain <*> walk ((name, name) : scope) codomain
    walk scope (RecordLit fields) =
        concat <$> traverse (field scope) (Dhall.Map.toList fields)
    walk scope expr =
        concat <$> traverse (walk scope) (toListOf Core.subExpressions expr)

    bind scope nameSrc name body = do
        let new = if srcStart nameSrc == target then newName else name
        inBody <- walk ((name, new) : scope) body
        return ([ (nameSrc, label new) | new /= name ] <> inBody)

    -- @{ x }@ is short for @{ x = x }@, and only this form has no span for
    -- the variable.
    field scope (key, RecordField (Just s0) (Var v) (Just s1) _) =
        let v' = renamedVar scope v
            keySrc = makeSrcForLabel (srcEnd s0) (srcStart s1) key
        in  Just [ (keySrc, label key <> " = " <> variableToken v') | v' /= v ]
    field scope (_, RecordField { recordFieldValue = value }) =
        walk scope value

-- | Edits for a record field.  Only selections that 'scopeFragments' ties to
--   the field can be rewritten, so anything else that might select it refuses
--   the rename.
fieldEdits :: NameDecl -> Text -> Expr Src Import -> Either Text [Edit]
fieldEdits declaration@(NameDecl _ oldName _) newName expr
    | unsafeFieldRename oldName newName expr =
        Left
            (   "Renaming " <> oldName <> " to " <> newName
            <>  " would change what other names refer to."
            )
    | any mightSelect (universeOf Core.subExpressions expr) =
        Left
            (   "The field " <> oldName
            <>  " is also used where its record cannot be determined, so it \
                \was not renamed."
            )
    | otherwise =
        Right
            [ (src, replacement src)
            | ScopeFragment src kind <- fragments
            , declarationOf kind == Just declaration
            ]
  where
    fragments = scopeFragments expr

    resolvedUses =
        Set.fromList [ srcStart src | ScopeFragment src (NameUse _) <- fragments ]

    mightSelect (Field _ (FieldSelection (Just s0) name (Just s1)))
        | name == oldName =
            srcStart (makeSrcForLabel (srcEnd s0) (srcStart s1) name)
                `Set.notMember` resolvedUses
    mightSelect (Project _ (Left names)) =
        oldName `elem` names
    mightSelect (Project _ (Right selector)) =
        or
            [ Dhall.Map.member oldName fields
            | Record fields <- universeOf Core.subExpressions selector
            ]
    mightSelect (With _ path _) =
        WithLabel oldName `elem` NonEmpty.toList path
    mightSelect (Merge handlers _ _) =
        case Core.shallowDenote handlers of
            RecordLit fields -> Dhall.Map.member oldName fields
            _ -> False
    mightSelect _ =
        False

    punned =
        Set.fromList
            [ srcStart (makeSrcForLabel (srcEnd s0) (srcStart s1) key)
            | RecordLit fields <- universeOf Core.subExpressions expr
            , (key, RecordField (Just s0) (Var _) (Just s1) _) <- Dhall.Map.toList fields
            ]

    replacement src
        | srcStart src `Set.member` punned = label newName <> " = " <> label oldName
        | otherwise = label newName

declarationOf :: ScopeKind a -> Maybe NameDecl
declarationOf (NameDeclaration declaration) = Just declaration
declarationOf (NameUse declaration) = Just declaration
declarationOf (ImportSite _) = Nothing

-- | Which declaration each name site belongs to, in source order.
shape :: Expr Src Import -> [(Bool, Maybe Int)]
shape expr =
    [ (isDeclaration kind, declarationOf kind >>= (`elemIndex` declarations))
    | ScopeFragment _ kind <- fragments
    ]
  where
    fragments = scopeFragments expr

    declarations =
        [ declaration | ScopeFragment _ (NameDeclaration declaration) <- fragments ]

    isDeclaration (NameDeclaration _) = True
    isDeclaration _ = False

-- | Record operations whose field identity is not a single declaration.
unsafeFieldRename :: Text -> Text -> Expr Src Import -> Bool
unsafeFieldRename oldName newName expr =
    any unsafe (universeOf Core.subExpressions expr)
  where
    unsafe Prefer{} = True
    unsafe Combine{} = True
    unsafe (Record fields) =
        Dhall.Map.member oldName fields || Dhall.Map.member newName fields
    unsafe (RecordLit fields) =
        Dhall.Map.member newName fields
    unsafe _ =
        False

-- | Rewrite @{ x }@ as @{ x = x }@ so a field rename that expands a pun
--   still compares equal to the original shape.
expandPuns :: Expr Src Import -> Expr Src Import
expandPuns = Core.shallowDenote

fieldCounts :: Expr Src Import -> [Int]
fieldCounts expr =
    [ count
    | node <- universeOf Core.subExpressions expr
    , count <- case node of
        Record fields -> [Dhall.Map.size fields]
        RecordLit fields -> [Dhall.Map.size fields]
        _ -> []
    ]
