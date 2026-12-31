{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Print-time common-subexpression elimination.
--
-- CSE rewrites a term the pretty-printer is about to show.  It does not
-- β-normalize, and it does not rename binders: two functions are shared only
-- when they are already written the same way.
--
-- Each @let@, λ, Π, and @?@ arm is its own scope.  A binding introduced for
-- one scope is not referenced from another, so a generated name cannot
-- capture a variable inside a nested function, and an import stays inside
-- its fallback.
module Dhall.Core.CSE
    ( CSEOptions (..)
    , defaultCSEOptions
    , cse
    , prettyWithCSE
    , prettyWithCSEUsing
    ) where

import Control.Monad                    (foldM)
import Control.Monad.Trans.State.Strict (State, evalState, get, modify')
import Data.ByteString                  (ByteString)
import Data.Foldable                    (foldl', toList)
import Data.HashMap.Strict              (HashMap)
import Data.Hashable                    (Hashable (hashWithSalt))
import Data.IntMap.Strict               (IntMap)
import Data.List                        (find, sortBy)
import Data.List.NonEmpty               (NonEmpty)
import Data.Ord                         (Down (..))
import Data.Text                        (Text)
import Data.Void                        (Void)
import Data.Word                        (Word64, Word8)
import GHC.Float                        (castDoubleToWord64)
import Numeric.Natural                  (Natural)
import Dhall.Map                        (Map)
import Dhall.Pretty.Internal
    ( ChooseCharacterSet (..)
    , docToStrictText
    , layout
    , prettyCharacterSet
    )
import Dhall.Syntax
import Prettyprinter                    (Pretty)
import Prelude

import qualified Data.ByteString     as ByteString
import qualified Data.HashMap.Strict as HashMap
import qualified Data.HashSet        as HashSet
import qualified Data.IntMap.Strict  as IntMap
import qualified Data.IntSet         as IntSet
import qualified Data.Sequence       as Seq
import qualified Data.Set            as Set
import qualified Data.Text           as Text
import qualified Data.Text.Encoding  as Encoding
import qualified Dhall.Map           as Map
import qualified Lens.Micro          as Lens
import qualified Prettyprinter       as Pretty

-- | How large a duplicate must be before it can become a @let@.
newtype CSEOptions = CSEOptions
    { cseMinNodes :: Int
      -- ^ Count of expression nodes.  Each union alternative counts as one
      -- extra node, so @\< A | B | C \>@ is larger than a single constructor.
      -- A text or bytes literal is measured by its printed length instead,
      -- so a long literal can still be hoisted.
    }
    deriving (Eq, Show)

-- | Hoist a duplicate of at least three nodes when the printed term shrinks.
defaultCSEOptions :: CSEOptions
defaultCSEOptions = CSEOptions { cseMinNodes = 3 }

-- | Hoist duplicated subexpressions into @let@ bindings.
--
-- An extracted type is named @_T1@, @_T2@, and so on: unions, record
-- types, function types, record-type combination, and @List@/@Optional@
-- applied to a type.  Record literals and other terms are @_1@, @_2@, ….
-- A name that already occurs anywhere in the expression is left alone,
-- including a name that occurs only under a nested binder.
--
-- Interning keeps the first rebuild of each shape, so a shape is shared
-- only when it can reconstruct every occurrence: lambda keys include the
-- binder name, union keys record which labels carry a payload, and
-- doubles are identified by their bits so @+0.0@ and @-0.0@ stay distinct.
-- Bindings are emitted in dependency order.  The rewritten term is kept
-- only when its layout in the selected character set is strictly smaller
-- than the original.  'cse' measures the Unicode layout.
cse :: (Eq a, Pretty a) => CSEOptions -> Expr Void a -> Expr Void a
cse = cseUsing Unicode

cseUsing :: (Eq a, Pretty a) => CharacterSet -> CSEOptions -> Expr Void a -> Expr Void a
cseUsing charset opts expression =
    let rewritten =
            evalState go (collectNames expression `HashSet.union` reservedIdentifiers)
    in if rewritten == expression
        then rewritten
        else keepIfSmaller charset expression rewritten
  where
    go = do
        (table, root) <- index opts emptyTable expression
        eliminate opts table root

-- | Keep the rewrite only when its layout in the selected charset is smaller.
-- Measuring the original stops once it is already larger than the rewrite.
keepIfSmaller :: Pretty a => CharacterSet -> Expr Void a -> Expr Void a -> Expr Void a
keepIfSmaller charset original rewritten =
    let rewrittenBytes = printedBytes charset rewritten
    in if layoutExceeds charset rewrittenBytes original
        then rewritten
        else original

-- | CSE for Unicode output and restore the annotations the printer expects.
prettyWithCSE :: (Eq a, Pretty a) => Maybe CSEOptions -> Expr s a -> Expr s a
prettyWithCSE = prettyWithCSEUsing Unicode

-- | CSE a denoted term using the output charset to measure savings.
--
-- 'Nothing' returns the expression unchanged.  This does not normalize:
-- a caller that wants a normal form normalizes first.
prettyWithCSEUsing :: (Eq a, Pretty a) => CharacterSet -> Maybe CSEOptions -> Expr s a -> Expr s a
prettyWithCSEUsing _ Nothing expr =
    expr
prettyWithCSEUsing charset (Just opts) expr =
    renote (cseUsing charset opts (denote expr))

-- | UTF-8 size of the layout.  Used only to decide whether CSE
-- shrunk the printed term; the size gate that chooses candidates is still
-- a heuristic over estimated node sizes.
printedBytes :: Pretty a => CharacterSet -> Expr Void a -> Int
printedBytes charset expr =
    ByteString.length
        (Encoding.encodeUtf8 (docToStrictText (prettyCharacterSet charset (renote expr))))

-- | Whether the layout is larger than @budget@ UTF-8 bytes.
-- Walking stops as soon as the budget is exceeded.
layoutExceeds :: Pretty a => CharacterSet -> Int -> Expr Void a -> Bool
layoutExceeds charset budget expr =
    go 0 (layout (prettyCharacterSet charset (renote expr)))
  where
    go n _
        | n > budget =
            True
    go _ Pretty.SEmpty =
        False
    go _ Pretty.SFail =
        False
    go n (Pretty.SChar c rest) =
        go (n + utf8CharBytes c) rest
    go n (Pretty.SText _ txt rest) =
        go (n + ByteString.length (Encoding.encodeUtf8 txt)) rest
    go n (Pretty.SLine indent rest) =
        go (n + 1 + indent) rest
    go n (Pretty.SAnnPush _ rest) =
        go n rest
    go n (Pretty.SAnnPop rest) =
        go n rest

    utf8CharBytes c
        | c <= '\x7F' = 1
        | c <= '\x7FF' = 2
        | c <= '\xFFFF' = 3
        | otherwise = 4

data Atom
    = AText !Text
    | AInt !Integer
    | ANat !Natural
    | ABool !Bool
    | ADouble !Word64
    | ABytes !ByteString
    deriving (Eq)

instance Hashable Atom where
    hashWithSalt salt atom =
        case atom of
            AText text ->
                hashWithSalt (hashWithSalt salt (0 :: Int)) text
            AInt integer ->
                hashWithSalt (hashWithSalt salt (1 :: Int)) integer
            ANat natural ->
                hashWithSalt (hashWithSalt salt (2 :: Int)) (toInteger natural)
            ABool bool ->
                hashWithSalt (hashWithSalt salt (3 :: Int)) bool
            ADouble double ->
                hashWithSalt (hashWithSalt salt (4 :: Int)) double
            ABytes bytes ->
                hashWithSalt (hashWithSalt salt (5 :: Int)) bytes

-- | Identity of one node in a scope: constructor, child identities, payload.
data Shape = Shape !Word8 ![Int] ![Atom]
    deriving (Eq)

instance Hashable Shape where
    hashWithSalt salt (Shape tag kids atoms) =
        hashWithSalt (hashWithSalt (hashWithSalt salt tag) kids) atoms

data Node a = Node
    { nodeKids :: ![Int]
    , nodeBytes :: !Int
    , nodeNodes :: !Int
    , nodeType :: !Bool
    , nodeLiteral :: !Bool
    , nodeShareable :: !Bool
    , nodeCount :: !Int
    , nodeBuild :: [Expr Void a] -> Expr Void a
    }

data Table a = Table
    { byShape :: !(HashMap Shape Int)
    , bySeal :: !(HashMap Int [(Expr Void a, Int)])
    , byId :: !(IntMap (Node a))
    , nextId :: !Int
    }

emptyTable :: Table a
emptyTable = Table HashMap.empty HashMap.empty IntMap.empty 0

type M = State (HashSet.HashSet Text)

index :: Eq a => CSEOptions -> Table a -> Expr Void a -> M (Table a, Int)
index opts table (Note _ expr) =
    index opts table expr
index opts table (Lam charset functionBinding body) = do
    (table1, typeId) <- index opts table (functionBindingAnnotation functionBinding)
    body' <- nested opts body
    (table2, bodyId) <- pure (seal table1 body')
    let name = functionBindingVariable functionBinding
    node table2 1 [AText name, charsetAtom charset] [typeId, bodyId] 1 1 True False \kids ->
        case kids of
            [typeExpr, bodyExpr] ->
                Lam charset (makeFunctionBinding name typeExpr) bodyExpr
            _ ->
                error "Dhall.Core.CSE.index: lambda shape did not match"
index opts table (Pi charset name type_ body) = do
    (table1, typeId) <- index opts table type_
    body' <- nested opts body
    (table2, bodyId) <- pure (seal table1 body')
    node table2 2 [AText name, charsetAtom charset] [typeId, bodyId] 1 1 True True \kids ->
        case kids of
            [typeExpr, bodyExpr] ->
                Pi charset name typeExpr bodyExpr
            _ ->
                error "Dhall.Core.CSE.index: function type shape did not match"
index opts table (Let binding body) = do
    (table1, annotationIds) <-
        case annotation binding of
            Nothing ->
                pure (table, [])
            Just (_, annotationExpr) -> do
                (table', annotationId) <- index opts table annotationExpr
                pure (table', [annotationId])
    (table2, valueId) <- index opts table1 (value binding)
    body' <- nested opts body
    (table3, bodyId) <- pure (seal table2 body')
    node table3 3 [AText (variable binding)] (annotationIds ++ [valueId, bodyId]) 4 1 True False
        \kids -> rebuildLet binding annotationIds kids
index opts table (ImportAlt left right) = do
    left' <- nested opts left
    right' <- nested opts right
    pure (seal table (ImportAlt left' right'))
index _ table (Const constant) =
    pure (frozen table 4 [AText (Text.pack (show constant))] 1 1 False False (Const constant))
index _ table (Var var@(V name index_)) =
    pure (frozen table 5 [AText name, AInt (fromIntegral index_)] (Text.length name) 1 False False (Var var))
index opts table (App function argument) =
    binary opts table 6 [] function argument 1 True (typeConstructor function) App
index opts table (Annot expression type_) =
    binary opts table 7 [] expression type_ 3 True False Annot
index _ table Bool =
    pure (frozen table 8 [] 4 1 False False Bool)
index _ table (BoolLit bool) =
    pure (frozen table 9 [ABool bool] (if bool then 4 else 5) 1 False False (BoolLit bool))
index opts table (BoolAnd left right) =
    binary opts table 10 [] left right 3 True False BoolAnd
index opts table (BoolOr left right) =
    binary opts table 11 [] left right 3 True False BoolOr
index opts table (BoolEQ left right) =
    binary opts table 12 [] left right 3 True False BoolEQ
index opts table (BoolNE left right) =
    binary opts table 13 [] left right 3 True False BoolNE
index opts table (BoolIf condition left right) =
    ternary opts table 14 [] condition left right 3 True False BoolIf
index _ table Bytes =
    pure (frozen table 15 [] 5 1 False False Bytes)
index _ table (BytesLit bytes) =
    -- @0x"…"@ prints two hex digits per byte, plus the @0x""@ wrapper.
    let printed = 4 + 2 * ByteString.length bytes
        (table1, identifier) =
            frozen table 16 [ABytes bytes] printed 1 (not (ByteString.null bytes)) False (BytesLit bytes)
    in pure (markLiteral table1 identifier, identifier)
index _ table Natural =
    pure (frozen table 17 [] 7 1 False False Natural)
index _ table (NaturalLit natural) =
    pure (frozen table 18 [ANat natural] (digits (toInteger natural)) 1 False False (NaturalLit natural))
index _ table NaturalFold =
    pure (builtin table 19 "Natural/fold" NaturalFold)
index _ table NaturalBuild =
    pure (builtin table 20 "Natural/build" NaturalBuild)
index _ table NaturalIsZero =
    pure (builtin table 21 "Natural/isZero" NaturalIsZero)
index _ table NaturalEven =
    pure (builtin table 22 "Natural/even" NaturalEven)
index _ table NaturalOdd =
    pure (builtin table 23 "Natural/odd" NaturalOdd)
index _ table NaturalToInteger =
    pure (builtin table 24 "Natural/toInteger" NaturalToInteger)
index _ table NaturalShow =
    pure (builtin table 25 "Natural/show" NaturalShow)
index _ table NaturalSubtract =
    pure (builtin table 26 "Natural/subtract" NaturalSubtract)
index opts table (NaturalPlus left right) =
    binary opts table 27 [] left right 3 True False NaturalPlus
index opts table (NaturalTimes left right) =
    binary opts table 28 [] left right 3 True False NaturalTimes
index _ table Integer =
    pure (frozen table 29 [] 7 1 False False Integer)
index _ table (IntegerLit integer) =
    pure (frozen table 30 [AInt integer] (digits integer + if integer < 0 then 1 else 0) 1 False False (IntegerLit integer))
index _ table IntegerClamp =
    pure (builtin table 31 "Integer/clamp" IntegerClamp)
index _ table IntegerNegate =
    pure (builtin table 32 "Integer/negate" IntegerNegate)
index _ table IntegerShow =
    pure (builtin table 33 "Integer/show" IntegerShow)
index _ table IntegerToDouble =
    pure (builtin table 34 "Integer/toDouble" IntegerToDouble)
index _ table Double =
    pure (frozen table 35 [] 6 1 False False Double)
index _ table (DoubleLit lit@(DhallDouble double)) =
    pure (frozen table 36 [ADouble (castDoubleToWord64 double)] 4 1 False False (DoubleLit lit))
index _ table DoubleShow =
    pure (builtin table 37 "Double/show" DoubleShow)
index _ table Text =
    pure (frozen table 38 [] 4 1 False False Text)
index opts table (TextLit (Chunks chunks suffix)) = do
    (table1, ids) <- indexMany opts table (map snd chunks)
    let texts = map fst chunks
        ownBytes = sum (map Text.length texts) + Text.length suffix + 2
    (table2, identifier) <-
        node table1 39 (map AText (texts ++ [suffix])) ids ownBytes 1 (ownBytes >= 8) False \kids ->
            TextLit (Chunks (zip texts kids) suffix)
    pure (markLiteral table2 identifier, identifier)
index opts table (TextAppend left right) =
    binary opts table 40 [] left right 3 True False TextAppend
index _ table TextReplace =
    pure (builtin table 41 "Text/replace" TextReplace)
index _ table TextShow =
    pure (builtin table 42 "Text/show" TextShow)
index _ table Date =
    pure (frozen table 43 [] 4 1 False False Date)
index _ table (DateLiteral day) =
    pure (frozen table 44 [AText (Text.pack (show day))] 10 1 False False (DateLiteral day))
index _ table DateShow =
    pure (builtin table 45 "Date/show" DateShow)
index _ table Time =
    pure (frozen table 46 [] 4 1 False False Time)
index _ table (TimeLiteral hour minute second fraction precision) =
    pure
        (frozen table 47
            [ AInt (fromIntegral hour)
            , AInt (fromIntegral minute)
            , AInt (fromIntegral second)
            , AInt fraction
            , AInt (fromIntegral precision)
            ]
            8
            1
            False
            False
            (TimeLiteral hour minute second fraction precision))
index _ table TimeShow =
    pure (builtin table 48 "Time/show" TimeShow)
index _ table TimeZone =
    pure (frozen table 49 [] 8 1 False False TimeZone)
index _ table (TimeZoneLiteral zone) =
    pure (frozen table 50 [AText (Text.pack (show zone))] 6 1 False False (TimeZoneLiteral zone))
index _ table TimeZoneShow =
    pure (builtin table 51 "TimeZone/show" TimeZoneShow)
index _ table List =
    pure (frozen table 52 [] 4 1 False False List)
index opts table (ListLit elementType elements) = do
    (table1, typeIds) <-
        case elementType of
            Nothing ->
                pure (table, [])
            Just type_ ->
                fmap (\(table', typeId) -> (table', [typeId])) (index opts table type_)
    (table2, elementIds) <- indexMany opts table1 (toList elements)
    node table2 53 [] (typeIds ++ elementIds) (2 + 2 * max 0 (Seq.length elements - 1)) 1 True False \kids ->
        case elementType of
            Nothing ->
                ListLit Nothing (Seq.fromList kids)
            Just _ ->
                case kids of
                    typeExpr : elementExprs ->
                        ListLit (Just typeExpr) (Seq.fromList elementExprs)
                    [] ->
                        error "Dhall.Core.CSE.index: list type disappeared"
index opts table (ListAppend left right) =
    binary opts table 54 [] left right 3 True False ListAppend
index _ table ListBuild =
    pure (builtin table 55 "List/build" ListBuild)
index _ table ListFold =
    pure (builtin table 56 "List/fold" ListFold)
index _ table ListLength =
    pure (builtin table 57 "List/length" ListLength)
index _ table ListHead =
    pure (builtin table 58 "List/head" ListHead)
index _ table ListLast =
    pure (builtin table 59 "List/last" ListLast)
index _ table ListIndexed =
    pure (builtin table 60 "List/indexed" ListIndexed)
index _ table ListReverse =
    pure (builtin table 61 "List/reverse" ListReverse)
index _ table Optional =
    pure (frozen table 62 [] 8 1 False False Optional)
index opts table (Some expr) =
    unary opts table 63 [] expr 1 True False Some
index _ table None =
    pure (frozen table 64 [] 4 1 False False None)
index opts table (Record fields) =
    indexFields opts table 65 True Record fields
index opts table (RecordLit fields) =
    indexFields opts table 66 False RecordLit fields
index opts table (Union alternatives) = do
    let pairs = Map.toList alternatives
        payloads = [ expr | (_, Just expr) <- pairs ]
        alternativeCount = length pairs
        ownBytes =
            2
                + sum (map (Text.length . fst) pairs)
                + 3 * max 0 (alternativeCount - 1)
                + 3 * length payloads
        -- Labels alone do not identify a union: @< A : Natural | B >@ and
        -- @< A | B : Natural >@ share those labels, and the payload child
        -- list is the same length.  Record whether each label has a payload.
        unionAtoms =
            concat
                [ [ AText label, ABool (isJustPayload payload) ]
                | (label, payload) <- pairs
                ]
    (table1, ids) <- indexMany opts table payloads
    node table1 67 unionAtoms ids ownBytes (1 + alternativeCount) True True \kids ->
        Union (Map.fromList (fillUnion pairs kids))
index opts table (Combine charset label left right) =
    binary opts table 68 [charsetAtom charset, maybe (AText "") AText label] left right (combineBytes label) True False
        (\l r -> Combine charset label l r)
index opts table (CombineTypes charset left right) =
    binary opts table 69 [charsetAtom charset] left right 3 True True (CombineTypes charset)
index opts table (Prefer charset annotation left right) =
    binary opts table 70 [charsetAtom charset, preferAtom annotation] left right 3 True False
        (Prefer charset annotation)
index opts table (RecordCompletion left right) =
    binary opts table 71 [] left right 2 True False RecordCompletion
index opts table (Merge handler record type_) =
    case type_ of
        Nothing ->
            binary opts table 72 [] handler record 6 True False (\handler' record' -> Merge handler' record' Nothing)
        Just typeExpr ->
            ternary opts table 72 [] handler record typeExpr 6 True False
                (\handler' record' type' -> Merge handler' record' (Just type'))
index opts table (ToMap record type_) =
    case type_ of
        Nothing ->
            unary opts table 73 [] record 6 True False (\record' -> ToMap record' Nothing)
        Just typeExpr ->
            binary opts table 73 [] record typeExpr 6 True False (\record' type' -> ToMap record' (Just type'))
index opts table (ShowConstructor expr) =
    unary opts table 74 [] expr (Text.length "showConstructor ") True False ShowConstructor
index opts table (Field record selection) =
    unary opts table 75 [AText (fieldSelectionLabel selection)] record
        (1 + Text.length (fieldSelectionLabel selection)) True False
        (\record' -> Field record' selection)
index opts table (Project record (Left labels)) =
    unary opts table 76 (map AText labels) record
        (3 + sum (map Text.length labels)) True False
        (\record' -> Project record' (Left labels))
index opts table (Project record (Right type_)) =
    binary opts table 77 [] record type_ 3 True False (\record' type' -> Project record' (Right type'))
index opts table (Assert expr) =
    unary opts table 78 [] expr (Text.length "assert : ") True False Assert
index opts table (Equivalent charset left right) =
    binary opts table 79 [charsetAtom charset] left right 3 True False (Equivalent charset)
index opts table (With record components update) =
    binary opts table 80 (map componentAtom (toList components)) record update
        (Text.length " with " + componentBytes components) True False
        (\record' update' -> With record' components update')
index _ table (Embed embedded) =
    pure (seal table (Embed embedded))

nested :: Eq a => CSEOptions -> Expr Void a -> M (Expr Void a)
nested opts expr = do
    (table, root) <- index opts emptyTable expr
    eliminate opts table root

node
    :: Table a
    -> Word8
    -> [Atom]
    -> [Int]
    -> Int
    -> Int
    -> Bool
    -> Bool
    -> ([Expr Void a] -> Expr Void a)
    -> M (Table a, Int)
node table tag atoms kids ownBytes ownNodes shareable union build =
    pure
        (let kidBytes = sum [ nodeBytes (byId table IntMap.! kid) | kid <- kids ]
             kidNodes = sum [ nodeNodes (byId table IntMap.! kid) | kid <- kids ]
         in stored table tag atoms kids (max 1 (ownBytes + kidBytes)) (ownNodes + kidNodes) shareable union build)

unary
    :: Eq a
    => CSEOptions
    -> Table a
    -> Word8
    -> [Atom]
    -> Expr Void a
    -> Int
    -> Bool
    -> Bool
    -> (Expr Void a -> Expr Void a)
    -> M (Table a, Int)
unary opts table tag atoms expr ownBytes shareable union build = do
    (table1, kid) <- index opts table expr
    node table1 tag atoms [kid] ownBytes 1 shareable union \kids ->
        case kids of
            [built] ->
                build built
            _ ->
                error "Dhall.Core.CSE.unary: child count did not match"

binary
    :: Eq a
    => CSEOptions
    -> Table a
    -> Word8
    -> [Atom]
    -> Expr Void a
    -> Expr Void a
    -> Int
    -> Bool
    -> Bool
    -> (Expr Void a -> Expr Void a -> Expr Void a)
    -> M (Table a, Int)
binary opts table tag atoms left right ownBytes shareable union build = do
    (table1, leftId) <- index opts table left
    (table2, rightId) <- index opts table1 right
    node table2 tag atoms [leftId, rightId] ownBytes 1 shareable union \kids ->
        case kids of
            [left', right'] ->
                build left' right'
            _ ->
                error "Dhall.Core.CSE.binary: child count did not match"

ternary
    :: Eq a
    => CSEOptions
    -> Table a
    -> Word8
    -> [Atom]
    -> Expr Void a
    -> Expr Void a
    -> Expr Void a
    -> Int
    -> Bool
    -> Bool
    -> (Expr Void a -> Expr Void a -> Expr Void a -> Expr Void a)
    -> M (Table a, Int)
ternary opts table tag atoms first second third ownBytes shareable union build = do
    (table1, firstId) <- index opts table first
    (table2, secondId) <- index opts table1 second
    (table3, thirdId) <- index opts table2 third
    node table3 tag atoms [firstId, secondId, thirdId] ownBytes 1 shareable union \kids ->
        case kids of
            [first', second', third'] ->
                build first' second' third'
            _ ->
                error "Dhall.Core.CSE.ternary: child count did not match"

indexMany :: Eq a => CSEOptions -> Table a -> [Expr Void a] -> M (Table a, [Int])
indexMany _ table [] =
    pure (table, [])
indexMany opts table (expr : exprs) = do
    (table1, identifier) <- index opts table expr
    (table2, identifiers) <- indexMany opts table1 exprs
    pure (table2, identifier : identifiers)

indexFields
    :: Eq a
    => CSEOptions
    -> Table a
    -> Word8
    -> Bool
    -> (Map Text (RecordField Void a) -> Expr Void a)
    -> Map Text (RecordField Void a)
    -> M (Table a, Int)
indexFields opts table tag isType constructor fields = do
    let pairs = Map.toList fields
    (table1, ids) <- indexMany opts table (map (recordFieldValue . snd) pairs)
    let ownBytes =
            2
                + sum [ Text.length label + 3 | (label, _) <- pairs ]
                + 2 * max 0 (length pairs - 1)
    node table1 tag (map (AText . fst) pairs) ids ownBytes 1 True isType \kids ->
        constructor
            (Map.fromList
                (zipWith (\(label, field) kid -> (label, field { recordFieldValue = kid })) pairs kids))

rebuildLet
    :: Binding Void a
    -> [Int]
    -> [Expr Void a]
    -> Expr Void a
rebuildLet binding annotationIds kids =
    case (annotation binding, annotationIds, kids) of
        (Nothing, [], valueExpr : bodyExpr : _) ->
            Let binding { value = valueExpr } bodyExpr
        (Just (src, _), [_], annotationExpr : valueExpr : bodyExpr : _) ->
            Let binding
                { annotation = Just (src, annotationExpr)
                , value = valueExpr
                } bodyExpr
        _ ->
            error "Dhall.Core.CSE.rebuildLet: binding shape did not match"

isJustPayload :: Maybe a -> Bool
isJustPayload Nothing = False
isJustPayload (Just _) = True

fillUnion
    :: [(Text, Maybe (Expr Void a))]
    -> [Expr Void a]
    -> [(Text, Maybe (Expr Void a))]
fillUnion [] _ =
    []
fillUnion ((label, Nothing) : rest) kids =
    (label, Nothing) : fillUnion rest kids
fillUnion ((label, Just _) : rest) (kid : kids) =
    (label, Just kid) : fillUnion rest kids
fillUnion _ _ =
    error "Dhall.Core.CSE.fillUnion: payload count did not match"

stored
    :: Table a
    -> Word8
    -> [Atom]
    -> [Int]
    -> Int
    -> Int
    -> Bool
    -> Bool
    -> ([Expr Void a] -> Expr Void a)
    -> (Table a, Int)
stored table tag atoms kids bytes nodes shareable union build =
    intern table (Shape tag kids atoms) kids bytes nodes union shareable build

-- | A node whose rebuilt form does not depend on rewritten children.
frozen
    :: Table a
    -> Word8
    -> [Atom]
    -> Int
    -> Int
    -> Bool
    -> Bool
    -> Expr Void a
    -> (Table a, Int)
frozen table tag atoms bytes nodes shareable union expr =
    stored table tag atoms [] bytes nodes shareable union (const expr)

-- | A finished nested scope, or an import, matched by its own structure.
--
-- The hash only chooses a bucket.  Equality decides whether two sealed
-- terms are the same, so a hash collision cannot merge different terms.
seal :: Eq a => Table a -> Expr Void a -> (Table a, Int)
seal table expr =
    let key = exprHash expr
        bucket = HashMap.findWithDefault [] key (bySeal table)
    in case find (\(found, _) -> found == expr) bucket of
        Just (_, identifier) ->
            (bump table identifier, identifier)
        Nothing ->
            let identifier = nextId table
                measured = treeSize expr
                node' = Node
                    { nodeKids = []
                    , nodeBytes = measured
                    , nodeNodes = measured
                    , nodeType = False
                    , nodeLiteral = False
                    , nodeShareable = False
                    , nodeCount = 1
                    , nodeBuild = const expr
                    }
                shape = Shape 255 [identifier] []
            in ( table
                    { byShape = HashMap.insert shape identifier (byShape table)
                    , bySeal = HashMap.insert key ((expr, identifier) : bucket) (bySeal table)
                    , byId = IntMap.insert identifier node' (byId table)
                    , nextId = identifier + 1
                    }
               , identifier
               )

intern
    :: Table a
    -> Shape
    -> [Int]
    -> Int
    -> Int
    -> Bool
    -> Bool
    -> ([Expr Void a] -> Expr Void a)
    -> (Table a, Int)
intern table shape kids bytes nodes union shareable build =
    case HashMap.lookup shape (byShape table) of
        Just identifier ->
            (bump table identifier, identifier)
        Nothing ->
            let identifier = nextId table
                node' = Node
                    { nodeKids = kids
                    , nodeBytes = bytes
                    , nodeNodes = nodes
                    , nodeType = union
                    , nodeLiteral = False
                    , nodeShareable = shareable
                    , nodeCount = 1
                    , nodeBuild = build
                    }
            in ( table
                    { byShape = HashMap.insert shape identifier (byShape table)
                    , byId = IntMap.insert identifier node' (byId table)
                    , nextId = identifier + 1
                    }
               , identifier
               )

-- | Text and bytes literals are one node.  The size gate uses their printed
-- length, which is stored in 'nodeBytes'.
markLiteral :: Table a -> Int -> Table a
markLiteral table identifier =
    table
        { byId =
            IntMap.adjust
                (\found -> found { nodeLiteral = True })
                identifier
                (byId table)
        }

bump :: Table a -> Int -> Table a
bump table identifier =
    table
        { byId =
            IntMap.adjust
                (\found -> found { nodeCount = nodeCount found + 1 })
                identifier
                (byId table)
        }

eliminate :: CSEOptions -> Table a -> Int -> M (Expr Void a)
eliminate opts table root = do
    let nodes = byId table
        descendants = descendantCounts nodes
        ordered = orderBindings nodes descendants (choose opts nodes descendants)
    names <- assignNames nodes ordered
    let nameOf identifier = IntMap.lookup identifier names
        rendered = expand nodes nameOf root
        bindings =
            [ (name, expandNode nodes nameOf identifier)
            | identifier <- ordered
            , Just name <- [nameOf identifier]
            ]
    pure (foldr (\(name, value) body -> Let (makeBinding name value) body) rendered bindings)

choose :: CSEOptions -> IntMap (Node a) -> IntMap (IntMap Int) -> [Int]
choose opts nodes descendants =
    go largestFirst IntMap.empty []
  where
    largestFirst =
        sortBy
            (\left right ->
                compare
                    (nodeBytes (nodes IntMap.! right))
                    (nodeBytes (nodes IntMap.! left)))
            (IntMap.keys nodes)

    go [] _removed chosen =
        chosen
    go (identifier : rest) removed chosen =
        let found = nodes IntMap.! identifier
            available = nodeCount found - IntMap.findWithDefault 0 identifier removed
            nameLength = if nodeType found then 3 else 2
            introduced = 11 + nameLength + max 0 (available - 1) * nameLength
            replaced = max 0 (available - 1) * nodeBytes found
            -- Literals are one node however long they print.  The minimum
            -- then counts that printed length, and the savings check still
            -- decides whether the @let@ is shorter than the copies.
            measured = if nodeLiteral found then nodeBytes found else nodeNodes found
        in if nodeShareable found
                && available >= 2
                && measured >= cseMinNodes opts
                && replaced > introduced
            then
                let removed' =
                        IntMap.foldlWithKey'
                            (\acc descendant multiplicity ->
                                IntMap.insertWith (+) descendant ((available - 1) * multiplicity) acc)
                            removed
                            (IntMap.findWithDefault IntMap.empty identifier descendants)
                in go rest removed' (identifier : chosen)
            else
                go rest removed chosen

-- | Emit chosen bindings so every generated name is in scope at its use.
--
-- A binding may mention another chosen binding only when that other node
-- is a descendant.  Ready nodes are those whose chosen descendants have
-- already been emitted.  Size breaks ties among ready nodes, largest
-- first.  The ready set is updated from reverse edges, so ordering stays
-- linear in the chosen nodes rather than rescanning every remaining node.
orderBindings :: IntMap (Node a) -> IntMap (IntMap Int) -> [Int] -> [Int]
orderBindings nodes descendants chosen =
    go remaining0 ready0 []
  where
    chosenSet = IntSet.fromList chosen

    chosenDescendants identifier =
        IntSet.filter
            (`IntSet.member` chosenSet)
            (IntMap.keysSet (IntMap.findWithDefault IntMap.empty identifier descendants))

    remaining0 =
        IntMap.fromList
            [ (identifier, IntSet.size (chosenDescendants identifier))
            | identifier <- chosen
            ]

    users =
        IntMap.fromListWith (++)
            [ (descendant, [identifier])
            | identifier <- chosen
            , descendant <- IntSet.toList (chosenDescendants identifier)
            ]

    -- 'Set.deleteFindMax' needs the larger size to compare greater, so the
    -- size is not wrapped in 'Down'.  'Down' on the identifier prefers the
    -- smaller id when sizes match, matching the previous largest-first order.
    readyKey identifier =
        (nodeBytes (nodes IntMap.! identifier), Down identifier)

    ready0 =
        Set.fromList
            [ (readyKey identifier, identifier)
            | identifier <- chosen
            , IntMap.findWithDefault 0 identifier remaining0 == 0
            ]

    go remaining ready emitted
        | Set.null ready =
            if IntMap.null remaining
                then reverse emitted
                else error "Dhall.Core.CSE.orderBindings: chosen bindings are cyclic"
        | otherwise =
            let ((_, next), ready') = Set.deleteFindMax ready
                remaining' = IntMap.delete next remaining
                dependents = IntMap.findWithDefault [] next users
                (remaining'', ready'') =
                    foldl' release (remaining', ready') dependents
            in go remaining'' ready'' (next : emitted)

    release (remaining, ready) identifier =
        case IntMap.lookup identifier remaining of
            Nothing ->
                (remaining, ready)
            Just count ->
                let count' = count - 1
                    remaining' = IntMap.insert identifier count' remaining
                    ready' =
                        if count' == 0
                            then Set.insert (readyKey identifier, identifier) ready
                            else ready
                in (remaining', ready')

-- Child ids are allocated before their parent, so folding keys in order
-- computes each node's descendants from children that are already done.
descendantCounts :: IntMap (Node a) -> IntMap (IntMap Int)
descendantCounts nodes =
    foldl' step IntMap.empty (IntMap.keys nodes)
  where
    step acc identifier =
        let kids = nodeKids (nodes IntMap.! identifier)
            direct = IntMap.fromListWith (+) [ (kid, 1) | kid <- kids ]
            deeper =
                IntMap.unionsWith (+)
                    [ IntMap.map (* multiplicity) (IntMap.findWithDefault IntMap.empty kid acc)
                    | (kid, multiplicity) <- IntMap.toList direct
                    ]
        in IntMap.insert identifier (IntMap.unionWith (+) direct deeper) acc

assignNames :: IntMap (Node a) -> [Int] -> M (IntMap Text)
assignNames nodes identifiers =
    foldM assign IntMap.empty identifiers
  where
    assign names identifier = do
        used <- get
        let found = nodes IntMap.! identifier
            prefix = if nodeType found then "_T" else "_"
            name = fresh prefix used
        modify' (HashSet.insert name)
        pure (IntMap.insert identifier name names)

fresh :: Text -> HashSet.HashSet Text -> Text
fresh prefix used =
    go (1 :: Int)
  where
    go n =
        let name = prefix <> Text.pack (show n)
        in if HashSet.member name used
            then go (n + 1)
            else name

expand :: IntMap (Node a) -> (Int -> Maybe Text) -> Int -> Expr Void a
expand nodes nameOf identifier =
    case nameOf identifier of
        Just name ->
            Var (V name 0)
        Nothing ->
            expandNode nodes nameOf identifier

expandNode :: IntMap (Node a) -> (Int -> Maybe Text) -> Int -> Expr Void a
expandNode nodes nameOf identifier =
    let found = nodes IntMap.! identifier
    in nodeBuild found (map (expand nodes nameOf) (nodeKids found))

collectNames :: Expr s a -> HashSet.HashSet Text
collectNames expr =
    names expr <> foldMap collectNames (Lens.toListOf subExpressions expr)
  where
    names (Var (V name _)) =
        HashSet.singleton name
    names (Let binding _) =
        HashSet.singleton (variable binding)
    names (Lam _ functionBinding _) =
        HashSet.singleton (functionBindingVariable functionBinding)
    names (Pi _ name _ _) =
        HashSet.singleton name
    names _ =
        HashSet.empty

builtin :: Table a -> Word8 -> Text -> Expr Void a -> (Table a, Int)
builtin table tag name expr =
    stored table tag [] [] (Text.length name) 1 False False (const expr)

-- | @List T@ and @Optional T@ are types.  @None T@ is a term.
typeConstructor :: Expr s a -> Bool
typeConstructor List =
    True
typeConstructor Optional =
    True
typeConstructor _ =
    False

charsetAtom :: ChooseCharacterSet -> Atom
charsetAtom AutoInferCharSet = AInt 0
charsetAtom (Specify ASCII) = AInt 1
charsetAtom (Specify Unicode) = AInt 2

preferAtom :: PreferAnnotation -> Atom
preferAtom PreferFromSource = AInt 0
preferAtom PreferFromCompletion = AInt 1

componentAtom :: WithComponent -> Atom
componentAtom (WithLabel label) = AText ("." <> label)
componentAtom WithQuestion = AText "?"

componentBytes :: NonEmpty WithComponent -> Int
componentBytes components =
    sum (map componentLength (toList components))
  where
    componentLength (WithLabel label) = 1 + Text.length label
    componentLength WithQuestion = 2

combineBytes :: Maybe Text -> Int
combineBytes Nothing = 3
combineBytes (Just label) = 3 + Text.length label

treeSize :: Expr s a -> Int
treeSize expr =
    1 + sum (map treeSize (Lens.toListOf subExpressions expr))

digits :: Integer -> Int
digits integer
    | integer < 0 = digits (negate integer)
    | integer < 10 = 1
    | otherwise = 1 + digits (integer `quot` 10)

-- | Bucket key for a sealed term.  Not an equality test.
exprHash :: Expr Void a -> Int
exprHash = go 0
  where
    go salt expr =
        hashWithSalt salt (payload expr, map (go salt) (Lens.toListOf subExpressions expr))

    payload (Var (V name index_)) =
        hashWithSalt (0 :: Int) (name, index_)
    payload (Lam _ functionBinding _) =
        hashWithSalt (1 :: Int) (functionBindingVariable functionBinding)
    payload (Pi _ name _ _) =
        hashWithSalt (2 :: Int) name
    payload (Let binding _) =
        hashWithSalt (3 :: Int) (variable binding)
    payload (Const constant) =
        hashWithSalt (4 :: Int) (show constant :: String)
    payload (BoolLit bool) =
        hashWithSalt (5 :: Int) bool
    payload (NaturalLit natural) =
        hashWithSalt (6 :: Int) (toInteger natural)
    payload (IntegerLit integer) =
        hashWithSalt (7 :: Int) integer
    payload (DoubleLit (DhallDouble double)) =
        hashWithSalt (8 :: Int) (castDoubleToWord64 double)
    payload (TextLit (Chunks chunks suffix)) =
        hashWithSalt (9 :: Int) (map fst chunks, suffix)
    payload (BytesLit bytes) =
        hashWithSalt (10 :: Int) bytes
    payload (Field _ selection) =
        hashWithSalt (11 :: Int) (fieldSelectionLabel selection)
    payload (Project _ (Left labels)) =
        hashWithSalt (12 :: Int) labels
    payload (Union alternatives) =
        hashWithSalt (13 :: Int) (map fst (Map.toList alternatives))
    payload (Record fields) =
        hashWithSalt (14 :: Int) (map fst (Map.toList fields))
    payload (RecordLit fields) =
        hashWithSalt (15 :: Int) (map fst (Map.toList fields))
    payload (Combine _ label _ _) =
        hashWithSalt (16 :: Int) label
    payload (With _ components _) =
        hashWithSalt (17 :: Int) (map componentAtom (toList components))
    payload (DateLiteral day) =
        hashWithSalt (18 :: Int) (show day :: String)
    payload (TimeZoneLiteral zone) =
        hashWithSalt (19 :: Int) (show zone :: String)
    payload other =
        hashWithSalt (20 :: Int) (length (Lens.toListOf subExpressions other))
