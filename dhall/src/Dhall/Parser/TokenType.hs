{-# LANGUAGE OverloadedStrings #-}

-- | Tokens shared by "Dhall.Parser.Lexer" and "Dhall.Parser.Grammar".
module Dhall.Parser.TokenType
    ( Buffer(..)
    , Tok(..)
    , TokKind(..)
    , slice
    , tokText
    , startPos
    , endPos
    , wsEndPos
    , spaceAfter
    , spanSrc
    , wsSrc
    , emptySrcAfter
    ) where

import Data.ByteString (ByteString)
import Data.Text       (Text)
import Dhall.Crypto    (SHA256Digest)
import Dhall.Src       (Src (..))
import Dhall.Syntax    (CharacterSet, Chunks, Expr, Import, ImportType, URL)
import Numeric.Natural (Natural)
import Text.Megaparsec (SourcePos (..), mkPos)

import qualified Data.Text.Array    as A
import qualified Data.Text.Internal as TI

-- | Per-input constants shared by every token.
data Buffer = Buffer
    { bufferArray :: !A.Array
    -- ^ Code units of the input; token offsets index this array
    , bufferFile  :: FilePath
    }

{-| A token.

    Offsets are code-unit offsets into 'bufferArray'.  Lines and columns follow
    Megaparsec's conventions (1-based, tabs advance to the next multiple of 8
    plus one), so 'Src' values agree with the Megaparsec parser.

    Every token also records where the whitespace (and comments) following it
    ends, which is where the next token starts.
-}
data Tok = Tok
    { tokKind   :: !TokKind
    , tokStart  :: {-# UNPACK #-} !Int
    , tokEnd    :: {-# UNPACK #-} !Int
    , tokWsEnd  :: {-# UNPACK #-} !Int
    , tokSLine  :: {-# UNPACK #-} !Int
    , tokSCol   :: {-# UNPACK #-} !Int
    , tokELine  :: {-# UNPACK #-} !Int
    , tokECol   :: {-# UNPACK #-} !Int
    , tokWLine  :: {-# UNPACK #-} !Int
    , tokWCol   :: {-# UNPACK #-} !Int
    , tokBuffer    :: !Buffer
    }

-- | Classification of a token, with its decoded value where it has one.
data TokKind
    = TkEOF
    -- Keywords
    | TkIf | TkThen | TkElse | TkLet | TkIn | TkAs | TkUsing | TkMerge
    | TkMissing | TkSome | TkToMap | TkAssert | TkWith | TkShowConstructor
    | TkForall !CharacterSet
    -- Literals
    | TkNatural Natural
    | TkInteger Integer
    | TkDouble !Double
    | TkInfinity
    | TkMinusInfinity
    | TkNaN
    | TkBytes ByteString
    | TkTemporal (Expr Src Import)
    | TkText (Chunks Src Import)
    -- ^ A complete text literal without interpolation
    | TkTextBegin !Bool Text
    -- ^ Text up to the first @${@; 'True' for single-quoted literals
    | TkTextMid Text
    -- ^ Text between @}@ and the next @${@
    | TkTextEnd Text
    -- ^ Text between the last @}@ and the closing quotes
    -- Names
    | TkLabel Text
    -- ^ A simple label that is neither a keyword nor a builtin, or the
    --   contents of a quoted label
    | TkBuiltin (Expr Src Import) Text
    -- Imports
    | TkLocal ImportType
    | TkEnv ImportType
    | TkUrl URL
    | TkHash SHA256Digest
    -- Operators and punctuation
    | TkLambda !CharacterSet
    | TkArrow !CharacterSet
    | TkEquiv !CharacterSet
    | TkCombine !CharacterSet
    | TkCombineTypes !CharacterSet
    | TkPrefer !CharacterSet
    | TkOr | TkAnd | TkPlus | TkTimes | TkTextAppend | TkListAppend
    | TkEQ | TkNE | TkImportAlt
    | TkDot | TkComplete | TkEqual | TkColon | TkAt | TkComma | TkBar
    | TkBraceL | TkBraceR | TkBrackL | TkBrackR | TkAngleL | TkAngleR
    | TkParenL | TkParenR

-- | Slice of the input between two offsets, sharing the input array.
slice :: Buffer -> Int -> Int -> Text
slice env start end
    | end > start = TI.Text (bufferArray env) start (end - start)
    | otherwise   = ""
{-# INLINE slice #-}

-- | Source text of a token.
tokText :: Tok -> Text
tokText t = slice (tokBuffer t) (tokStart t) (tokEnd t)

mkSourcePos :: Buffer -> Int -> Int -> SourcePos
mkSourcePos env line col = SourcePos (bufferFile env) (mkPos line) (mkPos col)
{-# INLINE mkSourcePos #-}

startPos, endPos, wsEndPos :: Tok -> SourcePos
startPos t = mkSourcePos (tokBuffer t) (tokSLine t) (tokSCol t)
endPos   t = mkSourcePos (tokBuffer t) (tokELine t) (tokECol t)
wsEndPos t = mkSourcePos (tokBuffer t) (tokWLine t) (tokWCol t)

-- | Whether whitespace or a comment follows the token.
spaceAfter :: Tok -> Bool
spaceAfter t = tokWsEnd t > tokEnd t
{-# INLINE spaceAfter #-}

{-| Span from the start of the first token to the end of the last one, or to
    the end of the whitespace that follows the last one when @trail@ is set.
-}
spanSrc :: Tok -> Tok -> Bool -> Src
spanSrc first lastTok trail
    | trail     =
        Src (startPos first) (wsEndPos lastTok)
            (slice env (tokStart first) (tokWsEnd lastTok))
    | otherwise =
        Src (startPos first) (endPos lastTok)
            (slice env (tokStart first) (tokEnd lastTok))
  where
    env = tokBuffer first

-- | Span of the whitespace that follows a token.
wsSrc :: Tok -> Src
wsSrc t = Src (endPos t) (wsEndPos t) (slice (tokBuffer t) (tokEnd t) (tokWsEnd t))

-- | Empty span at the end of a token.
emptySrcAfter :: Tok -> Src
emptySrcAfter t = let p = endPos t in Src p p ""
