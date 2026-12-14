{-# LANGUAGE CPP                   #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

{-| This module contains Dhall's parser combinators
-}

module Dhall.Parser.Combinators
    ( Parser(..)
    , SourcedException(..)
    , laxSrcEq
    , count
    , range
    , option
    , star
    , plus
    , satisfy
    , Dhall.Parser.Combinators.takeWhile
    , takeWhile1
    , spanWhile
    , spanWhile1
    , skipChunk
    , toMap
    , toMapWith
    , base
    , columnIncrement
    ) where


import Control.Applicative     (Alternative (..), liftA2)
import Control.Exception       (Exception)
import Control.Monad           (MonadPlus (..))
import Data.List               (foldl')
import Data.String             (IsString (..))
import Data.Text               (Text)
import Data.Void               (Void)
import Dhall.Map               (Map)
import Dhall.Src               (Src (..))
import Prettyprinter           (Pretty (..))
import Text.Parser.Combinators (try, (<?>))
import Text.Parser.Token       (TokenParsing (..))

import qualified Control.Monad.Fail
import qualified Data.Char                   as Char
import qualified Data.Text
import qualified Dhall.Map
import qualified Dhall.Pretty
import qualified Prettyprinter.Render.String as Pretty
import qualified Text.Megaparsec
import qualified Text.Megaparsec.Char
#if MIN_VERSION_megaparsec(9,7,0)
import qualified Text.Megaparsec.Unicode as Unicode
#endif
import qualified Text.Parser.Char
import qualified Text.Parser.Combinators
import qualified Text.Parser.Token.Style

import Text.Megaparsec
    ( Pos
    , PosState (..)
    , SourcePos (..)
    , State (..)
    , mkPos
    , unPos
    )

-- | An exception annotated with a `Src` span
data SourcedException e = SourcedException Src e

instance Exception e => Exception (SourcedException e)

instance Show e => Show (SourcedException e) where
    show (SourcedException source exception) =
            show exception
        <>  "\n"
        <>  "\n"
        <>  Pretty.renderString
                (Dhall.Pretty.layout (pretty source))

-- | Doesn't force the 'Data.Text.Text' part
laxSrcEq :: Src -> Src -> Bool
laxSrcEq (Src p q _) (Src p' q' _) = eq p p' && eq q q'
  where
    -- Don't compare filename (which is FilePath = String)
    eq  :: Text.Megaparsec.SourcePos -> Text.Megaparsec.SourcePos -> Bool
    eq (Text.Megaparsec.SourcePos _ a b) (Text.Megaparsec.SourcePos _ a' b') =
        a == a' && b == b'
{-# INLINE laxSrcEq #-}

{-| A `Parser` that is almost identical to
    @"Text.Megaparsec".`Text.Megaparsec.Parsec`@ except treating Haskell-style
    comments as whitespace
-}
newtype Parser a = Parser { unParser :: Text.Megaparsec.Parsec Void Text a }

instance Functor Parser where
    fmap f (Parser x) = Parser (fmap f x)
    {-# INLINE fmap #-}

    f <$ Parser x = Parser (f <$ x)
    {-# INLINE (<$) #-}

instance Applicative Parser where
    pure = Parser . pure
    {-# INLINE pure #-}

    Parser f <*> Parser x = Parser (f <*> x)
    {-# INLINE (<*>) #-}

    Parser a <* Parser b = Parser (a <* b)
    {-# INLINE (<*) #-}

    Parser a *> Parser b = Parser (a *> b)
    {-# INLINE (*>) #-}

instance Monad Parser where
    return = pure
    {-# INLINE return #-}

    (>>) = (*>)
    {-# INLINE (>>) #-}

    Parser n >>= k = Parser (n >>= unParser . k)
    {-# INLINE (>>=) #-}

#if !(MIN_VERSION_base(4,13,0))
    fail = Control.Monad.Fail.fail
    {-# INLINE fail #-}
#endif

instance Control.Monad.Fail.MonadFail Parser where
    fail = Parser . Control.Monad.Fail.fail
    {-# INLINE fail #-}

instance Alternative Parser where
    empty = Parser empty
    -- {-# INLINE empty #-}

    Parser a <|> Parser b = Parser (a <|> b)
    -- {-# INLINE (<|>) #-}

    some (Parser a) = Parser (some a)
    -- {-# INLINE some #-}

    many (Parser a) = Parser (many a)
    -- {-# INLINE many #-}

instance MonadPlus Parser where
    mzero = empty
    -- {-# INLINE mzero #-}

    mplus = (<|>)
    -- {-# INLINE mplus #-}

instance Text.Megaparsec.MonadParsec Void Text Parser where
    parseError e = Parser (Text.Megaparsec.parseError e)

    label l (Parser p) = Parser (Text.Megaparsec.label l p)

    hidden (Parser p) = Parser (Text.Megaparsec.hidden p)

    try (Parser p) = Parser (Text.Megaparsec.try p)

    lookAhead (Parser p) = Parser (Text.Megaparsec.lookAhead p)

    notFollowedBy (Parser p) = Parser (Text.Megaparsec.notFollowedBy p)

    withRecovery e (Parser p) = Parser (Text.Megaparsec.withRecovery (unParser . e) p)

    observing (Parser p) = Parser (Text.Megaparsec.observing p)

    eof = Parser Text.Megaparsec.eof

    token f e = Parser (Text.Megaparsec.token f e)

    tokens f ts = Parser (Text.Megaparsec.tokens f ts)

    takeWhileP s f = Parser (Text.Megaparsec.takeWhileP s f)

    takeWhile1P s f = Parser (Text.Megaparsec.takeWhile1P s f)

    takeP s n = Parser (Text.Megaparsec.takeP s n)

    getParserState = Parser Text.Megaparsec.getParserState
    {-# INLINE getParserState #-}

    updateParserState f = Parser (Text.Megaparsec.updateParserState f)

#if MIN_VERSION_megaparsec(9,4,0)
    mkParsec f = Parser (Text.Megaparsec.mkParsec f)
#endif

instance Semigroup a => Semigroup (Parser a) where
    (<>) = liftA2 (<>)

instance (Semigroup a, Monoid a) => Monoid (Parser a) where
    mempty = pure mempty

instance IsString a => IsString (Parser a) where
    fromString x = fromString x <$ Text.Megaparsec.Char.string (fromString x)

instance Text.Parser.Combinators.Parsing Parser where
  try = Text.Megaparsec.try

  (<?>) = (Text.Megaparsec.<?>)

  skipMany = Text.Megaparsec.skipMany

  skipSome = Text.Megaparsec.skipSome

  unexpected = fail

  eof = Parser Text.Megaparsec.eof

  notFollowedBy = Text.Megaparsec.notFollowedBy

instance Text.Parser.Char.CharParsing Parser where
  satisfy = Parser . Text.Megaparsec.satisfy

  char = Text.Megaparsec.Char.char

  notChar = Text.Megaparsec.Char.char

  anyChar = Text.Megaparsec.anySingle

  string = fmap Data.Text.unpack . Text.Megaparsec.Char.string . fromString

  text = Text.Megaparsec.Char.string

instance TokenParsing Parser where
    someSpace =
        Text.Parser.Token.Style.buildSomeSpaceParser
            (Parser (Text.Megaparsec.skipSome (Text.Megaparsec.satisfy Char.isSpace)))
            Text.Parser.Token.Style.haskellCommentStyle

    highlight _ = id

    semi = token (Text.Megaparsec.Char.char ';' <?> ";")

-- | @count n p@ parses @n@ occurrences of @p@
count :: (Semigroup a, Monoid a) => Int -> Parser a -> Parser a
count n parser = mconcat (replicate n parser)

-- | @range lo hi p@ parses @n@ ocurrences of @p@ where @lo <= n <= hi@
range :: (Semigroup a, Monoid a) => Int -> Int -> Parser a -> Parser a
range minimumBound maximumMatches parser =
    count minimumBound parser <> loop maximumMatches
  where
    loop 0 = mempty
    loop n = (parser <> loop (n - 1)) <|> mempty

-- | @option p@ tries to apply parser @p@ returning @mempty@ if parsing failed
option :: (Alternative f, Monoid a) => f a -> f a
option p = p <|> pure mempty

-- | @star p@ tries to apply a parser @0@ or more times
star :: (Alternative f, Monoid a) => f a -> f a
star p = plus p <|> pure mempty

-- | @plus p@ tries to apply a parser @1@ or more times
plus :: (Alternative f, Monoid a) => f a -> f a
plus p = mappend <$> p <*> star p

-- | @satisfy p@ creates a parser that consumes and return the next character
--   if it satisfies the predicate @p@
satisfy :: (Char -> Bool) -> Parser Text
satisfy = fmap Data.Text.singleton . Text.Parser.Char.satisfy

-- | @takeWhile p@ creates a parser that accepts the longest sequence of characters
--   that match the given predicate possibly returning an empty sequence
takeWhile :: (Char -> Bool) -> Parser Text
takeWhile predicate = Parser (Text.Megaparsec.takeWhileP Nothing predicate)

-- | @takeWhile1 p@ creates a parser that accepts the longest sequence of characters
--   that match the given predicate. It fails when no character was consumed
takeWhile1 :: (Char -> Bool) -> Parser Text
takeWhile1 predicate = Parser (Text.Megaparsec.takeWhile1P Nothing predicate)

-- | Like 'takeWhile', but long runs update 'SourcePos' in bulk.
--
-- Short runs (≤ 'bulkSpanThreshold') only bump 'stateOffset', matching
-- 'takeWhileP', so one-space gaps in real files do not call 'getSourcePos'.
-- Longer newline-free runs bump the column from 'Data.Text.length' instead of
-- leaving a later 'getSourcePos' to walk every character.
spanWhile :: (Char -> Bool) -> Parser Text
spanWhile predicate = Parser $ do
    input <- Text.Megaparsec.getInput
    let (prefix, rest) = Data.Text.span predicate input
        n              = Data.Text.length prefix
    if n == 0
        then pure prefix
        else
            let predForbidsBreak = not (predicate '\n' || predicate '\t')
            in  consumeRun n prefix rest predForbidsBreak *> pure prefix

-- | Like 'spanWhile', but fails if no character was consumed.
spanWhile1 :: (Char -> Bool) -> Parser Text
spanWhile1 predicate = do
    prefix <- spanWhile predicate
    if Data.Text.null prefix
        then empty
        else pure prefix

-- | Drop an exact prefix of the remaining input.
--
-- Short prefixes use the same offset-only path as 'spanWhile'; long ones
-- update source position in bulk.
skipChunk :: Text -> Parser ()
skipChunk chunk
    | Data.Text.null chunk = pure ()
    | otherwise            = Parser $ do
        input <- Text.Megaparsec.getInput
        case Data.Text.stripPrefix chunk input of
            Nothing   -> fail "skipChunk: prefix mismatch"
            Just rest -> consumeRun (Data.Text.length chunk) chunk rest False

-- Runs longer than this get a bulk SourcePos update.
bulkSpanThreshold :: Int
bulkSpanThreshold = 16

consumeRun
    :: Int -> Text -> Text -> Bool -> Text.Megaparsec.Parsec Void Text ()
consumeRun n prefix rest predForbidsBreak
    | n <= bulkSpanThreshold =
        Text.Megaparsec.updateParserState (advanceOffset n rest)
    | otherwise = do
        _ <- Text.Megaparsec.getSourcePos
        -- If the predicate cannot match newline or tab, the run is
        -- newline-free without scanning it.
        let newlineFree =
                predForbidsBreak || not (Data.Text.any isBreak prefix)
        Text.Megaparsec.updateParserState
            (advanceState n prefix rest newlineFree)

isBreak :: Char -> Bool
isBreak c = c == '\n' || c == '\t'

advanceOffset
    :: Int
    -> Text
    -> Text.Megaparsec.State Text e
    -> Text.Megaparsec.State Text e
advanceOffset n rest st =
    st
        { stateInput  = rest
        , stateOffset = stateOffset st + n
        }

advanceState
    :: Int
    -> Text
    -> Text
    -> Bool
    -> Text.Megaparsec.State Text e
    -> Text.Megaparsec.State Text e
advanceState n prefix rest newlineFree st =
    let offset' = stateOffset st + n
        pst     = statePosState st
        tab     = pstateTabWidth pst
        pos'    = advanceSourcePos tab newlineFree (pstateSourcePos pst) prefix
        prefix' =
            if newlineFree || not (Data.Text.any (== '\n') prefix)
                then pstateLinePrefix pst
                else ""
        pst'    = pst
            { pstateInput      = rest
            , pstateOffset     = offset'
            , pstateSourcePos  = pos'
            , pstateLinePrefix = prefix'
            }
    in  st
            { stateInput    = rest
            , stateOffset   = offset'
            , statePosState = pst'
            }

-- When the consumed run cannot contain newline or tab, bump the column from
-- Text.length. Do not scan the run with Text.all: that walk is the cost we
-- are trying to avoid.
advanceSourcePos :: Pos -> Bool -> SourcePos -> Text -> SourcePos
advanceSourcePos tabWidth newlineFree pos t
    | newlineFree =
        pos { sourceColumn = mkPos (unPos (sourceColumn pos) + textColumns t) }
    | otherwise =
        Data.Text.foldl' (advanceOne (unPos tabWidth)) pos t

advanceOne :: Int -> SourcePos -> Char -> SourcePos
advanceOne tabWidth (SourcePos name line col) c =
    case c of
        '\n' -> SourcePos name (mkPos (unPos line + 1)) (mkPos 1)
        '\t' ->
            let c0 = unPos col
                c1 = c0 + tabWidth - ((c0 - 1) `mod` tabWidth)
            in  SourcePos name line (mkPos c1)
        _ -> SourcePos name line (mkPos (unPos col + columnIncrement c))

-- | Columns a character occupies in a 'SourcePos'.
--
-- Megaparsec 9.7 counts a wide character as two columns.  Older releases
-- count every non-tab character as one.  The lexer uses the same rule so the
-- two parsers record the same spans.
columnIncrement :: Char -> Int
#if MIN_VERSION_megaparsec(9,7,0)
columnIncrement c
    | Unicode.isWideChar c = 2
    | otherwise            = 1
#else
columnIncrement _ = 1
#endif

textColumns :: Text -> Int
#if MIN_VERSION_megaparsec(9,7,0)
textColumns = Data.Text.foldl' (\n c -> n + columnIncrement c) 0
#else
textColumns = Data.Text.length
#endif

-- | Creates a map with the given key-value pairs, failing if there was a
--   duplicate key.
toMap :: [(Text, a)] -> Parser (Map Text a)
toMap kvs = Dhall.Map.unorderedTraverseWithKey (\_k v -> v) m
  where
    m = Dhall.Map.fromListWithKey err (map (\(k, v) -> (k, pure v)) kvs)

    err k _v1 _v2 = Text.Parser.Combinators.unexpected
                        ("duplicate field: " ++ Data.Text.unpack k)

-- | Creates a 'Map Text a' using the provided combining function and the
--   key-value pairs
toMapWith
    :: (Text -> Parser a -> Parser a -> Parser a)
    -> [(Text, a)]
    -> Parser (Map Text a)
toMapWith combine kvs = sequence m
  where
    m = Dhall.Map.fromListWithKey combine (map (\(k, v) -> (k, pure v)) kvs)

-- | Convert a list of digits to the equivalent number
base :: Num n => [Char] -> n -> n
digits `base` b = foldl' snoc 0 (map (fromIntegral . digitToNumber) digits)
  where
    snoc result number = result * b + number

    digitToNumber c
        | '0' <= c && c <= '9' = 0x0 + Char.ord c - Char.ord '0'
        | 'A' <= c && c <= 'F' = 0xA + Char.ord c - Char.ord 'A'
        | 'a' <= c && c <= 'f' = 0xa + Char.ord c - Char.ord 'a'
        | otherwise = error "Invalid hexadecimal digit"
