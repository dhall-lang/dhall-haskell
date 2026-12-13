{
{-# LANGUAGE BangPatterns      #-}
{-# LANGUAGE CPP               #-}
{-# LANGUAGE MagicHash         #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedTuples     #-}
{-# OPTIONS_GHC -Wno-unused-imports -Wno-missing-signatures -Wno-unused-matches -Wno-name-shadowing -Wno-incomplete-patterns -Wno-unused-top-binds -Wno-tabs #-}

{-| The lexer used by "Dhall.Parser.Grammar".

    The Alex automaton recognizes keywords, builtins, labels, operators and
    the prefixes of literals and imports.  Whitespace, comments, the bodies
    of text literals, digit runs and imports are scanned by hand: nested
    block comments and string interpolation are not regular, and the
    remaining cases are faster or simpler outside the automaton.

    After every token the lexer skips the following whitespace, so each token
    knows where the next one starts.  The grammar uses that both to enforce
    the places where the standard requires whitespace and to build the
    whitespace 'Src' spans that "Dhall.Parser.Expression" records.
-}
module Dhall.Parser.Lexer
    ( LexState
    , LexError(..)
    , Next(..)
    , initLexState
    , nextToken
    , lexTokenCount
    ) where

import Data.Bits       ((.&.))
import Data.Text       (Text)
import Data.Word       (Word8)
import Dhall.Parser.TokenType
import Dhall.Src       (Src)
import Dhall.Syntax
import Numeric.Natural (Natural)

import qualified Data.ByteString          as ByteString
import qualified Data.ByteString.Base16   as Base16
import qualified Data.Char                as Char
import qualified Data.Text                as Text
import qualified Data.Text.Array          as A
import qualified Data.Text.Encoding       as Text.Encoding
import qualified Data.Text.Internal       as TI
import qualified Data.Text.Unsafe         as U
import qualified Dhall.Crypto
import qualified Dhall.Parser.Combinators as Combinators
import qualified Dhall.Parser.Expression  as Expression
import qualified Dhall.Parser.Token       as Token
import qualified Text.Megaparsec
}

$digit  = [0-9]
$hexdig = [0-9A-Fa-f]
$bindig = [01]
$alpha  = [A-Za-z]
$ident0 = [A-Za-z_]
$ident1 = [A-Za-z0-9_\-\/]
$quoted = [\x20-\x5F\x61-\x7E]
$posix  = [\x20-\x21\x23-\x3C\x3E-\x5B\x5D-\x7E]

@date   = $digit{4} "-" $digit{2} "-" $digit{2}
@time   = $digit{2} ":" $digit{2} ":" $digit{2} ("." $digit+)?
@tzh    = [\+\-] $digit{2} ":" $digit{2}
@posixc = $posix | \\ [\"\\abfnrtv]

tokens :-

"if"                { AFixed TkIf }
"then"              { AFixed TkThen }
"else"              { AFixed TkElse }
"let"               { AFixed TkLet }
"in"                { AFixed TkIn }
"as"                { AFixed TkAs }
"using"             { AFixed TkUsing }
"merge"             { AFixed TkMerge }
"missing"           { AFixed TkMissing }
"Some"              { AFixed TkSome }
"toMap"             { AFixed TkToMap }
"assert"            { AFixed TkAssert }
"with"              { AFixed TkWith }
"showConstructor"   { AFixed TkShowConstructor }
"forall"            { AFixed (TkForall ASCII) }
∀                   { AFixed (TkForall Unicode) }
"Infinity"          { AFixed TkInfinity }
"-Infinity"         { AFixed TkMinusInfinity }
"NaN"               { AFixed TkNaN }

"Natural/fold"      { ABuiltin NaturalFold "Natural/fold" }
"Natural/build"     { ABuiltin NaturalBuild "Natural/build" }
"Natural/isZero"    { ABuiltin NaturalIsZero "Natural/isZero" }
"Natural/even"      { ABuiltin NaturalEven "Natural/even" }
"Natural/odd"       { ABuiltin NaturalOdd "Natural/odd" }
"Natural/toInteger" { ABuiltin NaturalToInteger "Natural/toInteger" }
"Natural/show"      { ABuiltin NaturalShow "Natural/show" }
"Natural/subtract"  { ABuiltin NaturalSubtract "Natural/subtract" }
"Integer/toDouble"  { ABuiltin IntegerToDouble "Integer/toDouble" }
"Integer/show"      { ABuiltin IntegerShow "Integer/show" }
"Integer/negate"    { ABuiltin IntegerNegate "Integer/negate" }
"Integer/clamp"     { ABuiltin IntegerClamp "Integer/clamp" }
"Double/show"       { ABuiltin DoubleShow "Double/show" }
"List/build"        { ABuiltin ListBuild "List/build" }
"List/fold"         { ABuiltin ListFold "List/fold" }
"List/length"       { ABuiltin ListLength "List/length" }
"List/head"         { ABuiltin ListHead "List/head" }
"List/last"         { ABuiltin ListLast "List/last" }
"List/indexed"      { ABuiltin ListIndexed "List/indexed" }
"List/reverse"      { ABuiltin ListReverse "List/reverse" }
"Text/show"         { ABuiltin TextShow "Text/show" }
"Text/replace"      { ABuiltin TextReplace "Text/replace" }
"Date/show"         { ABuiltin DateShow "Date/show" }
"Time/show"         { ABuiltin TimeShow "Time/show" }
"TimeZone/show"     { ABuiltin TimeZoneShow "TimeZone/show" }
"Bool"              { ABuiltin Bool "Bool" }
"True"              { ABuiltin (BoolLit True) "True" }
"False"             { ABuiltin (BoolLit False) "False" }
"Optional"          { ABuiltin Optional "Optional" }
"None"              { ABuiltin None "None" }
"Natural"           { ABuiltin Natural "Natural" }
"Integer"           { ABuiltin Integer "Integer" }
"Double"            { ABuiltin Double "Double" }
"Text"              { ABuiltin Text "Text" }
"Bytes"             { ABuiltin Bytes "Bytes" }
"Date"              { ABuiltin Date "Date" }
"Time"              { ABuiltin Time "Time" }
"TimeZone"          { ABuiltin TimeZone "TimeZone" }
"List"              { ABuiltin List "List" }
"Type"              { ABuiltin (Const Type) "Type" }
"Kind"              { ABuiltin (Const Kind) "Kind" }
"Sort"              { ABuiltin (Const Sort) "Sort" }

$ident0 $ident1*    { ALabel }
\x60 $quoted* \x60  { AQuotedLabel }

"||"                { AFixed TkOr }
"&&"                { AFixed TkAnd }
"++"                { AFixed TkTextAppend }
"+"                 { AFixed TkPlus }
"*"                 { AFixed TkTimes }
"#"                 { AFixed TkListAppend }
"?"                 { AFixed TkImportAlt }
"==="               { AFixed (TkEquiv ASCII) }
"=="                { AFixed TkEQ }
"="                 { AFixed TkEqual }
"!="                { AFixed TkNE }
"->"                { AFixed (TkArrow ASCII) }
"//" \\ \\          { AFixed (TkCombineTypes ASCII) }
"//"                { AFixed (TkPrefer ASCII) }
"/" \\              { AFixed (TkCombine ASCII) }
"::"                { AFixed TkComplete }
":"                 { AFixed TkColon }
"."                 { AFixed TkDot }
"@"                 { AFixed TkAt }
","                 { AFixed TkComma }
"|"                 { AFixed TkBar }
"{"                 { ABraceL }
"}"                 { ABraceR }
"["                 { AFixed TkBrackL }
"]"                 { AFixed TkBrackR }
"<"                 { AFixed TkAngleL }
">"                 { AFixed TkAngleR }
"("                 { AFixed TkParenL }
")"                 { AFixed TkParenR }
\\                  { AFixed (TkLambda ASCII) }
λ                   { AFixed (TkLambda Unicode) }
→                   { AFixed (TkArrow Unicode) }
≡                   { AFixed (TkEquiv Unicode) }
∧                   { AFixed (TkCombine Unicode) }
⩓                   { AFixed (TkCombineTypes Unicode) }
⫽                   { AFixed (TkPrefer Unicode) }

\"                  { ADoubleQuote }
"''" \n             { ASingleQuote }
"''" \r \n          { ASingleQuote }

"./"                { APath }
"../"               { APath }
"~/"                { APath }
"/"                 { APath }
"http://"           { AHttp 4 }
"https://"          { AHttp 5 }
"env:" [A-Za-z_] [A-Za-z0-9_]*    { AEnv }
"env:" \" @posixc+ \"             { AEnv }
"sha256:" $hexdig{64}             { AHash }

[\+\-]? $digit      { ANumber }
"0x" $hexdig        { AHexNatural }
"0b" $bindig        { ABinNatural }
[\+\-] "0x" $hexdig { ASignedHex }
[\+\-] "0b" $bindig { ASignedBin }
"0x" \" ($hexdig $hexdig)* \"     { ABytes }

@date [Tt] @time (Z | @tzh)?      { ATemporal }
@time (Z | @tzh)?                 { ATemporal }
@date                             { ATemporal }
@tzh                              { ATemporal }

{
-- | What to do after the automaton matched a token.
data Act
    = AFixed !TokKind
    | ABuiltin (Expr Src Import) Text
    | ALabel
    | AQuotedLabel
    | ABraceL
    | ABraceR
    | ADoubleQuote
    | ASingleQuote
    | APath
    | AHttp !Int
    | AEnv
    | AHash
    | ANumber
    | AHexNatural
    | ABinNatural
    | ASignedHex
    | ASignedBin
    | ABytes
    | ATemporal

------------------------------------------------------------------------------
-- Alex input: code units of the input array

#if MIN_VERSION_text(2,0,0)
data AlexInput = AlexInput !A.Array !Int !Int

alexGetByte :: AlexInput -> Maybe (Word8, AlexInput)
alexGetByte (AlexInput arr off end)
    | off < end = Just (A.unsafeIndex arr off, AlexInput arr (off + 1) end)
    | otherwise = Nothing
{-# INLINE alexGetByte #-}

inputOffset :: AlexInput -> Int
inputOffset (AlexInput _ off _) = off

mkInput :: A.Array -> Int -> Int -> AlexInput
mkInput = AlexInput
#else
-- UTF-16 input: feed the automaton the UTF-8 encoding of each character
data AlexInput = AlexInput !A.Array !Int !Int [Word8]

alexGetByte :: AlexInput -> Maybe (Word8, AlexInput)
alexGetByte (AlexInput arr off end (b : bs)) = Just (b, AlexInput arr off end bs)
alexGetByte (AlexInput arr off end [])
    | off < end =
        let U.Iter c d = charAt arr off
        in  case utf8Encode c of
                b : bs -> Just (b, AlexInput arr (off + d) end bs)
                []     -> Nothing
    | otherwise = Nothing

utf8Encode :: Char -> [Word8]
utf8Encode = ByteString.unpack . Text.Encoding.encodeUtf8 . Text.singleton

inputOffset :: AlexInput -> Int
inputOffset (AlexInput _ off _ _) = off

mkInput :: A.Array -> Int -> Int -> AlexInput
mkInput arr off end = AlexInput arr off end []
#endif

alexInputPrevChar :: AlexInput -> Char
alexInputPrevChar _ = '\n'

------------------------------------------------------------------------------
-- Code units

unitAt :: A.Array -> Int -> Int
unitAt arr i = fromIntegral (A.unsafeIndex arr i)
{-# INLINE unitAt #-}

charAt :: A.Array -> Int -> U.Iter
charAt arr i = U.iter (TI.Text arr 0 0) i
{-# INLINE charAt #-}

-- | Whether a code unit starts a character (as opposed to continuing one)
isCharStart :: Int -> Bool
#if MIN_VERSION_text(2,0,0)
isCharStart u = u < 0x80 || u >= 0xC0
#else
isCharStart u = u < 0xDC00 || u > 0xDFFF
#endif
{-# INLINE isCharStart #-}

-- | The grammar's @valid-non-ascii@, for characters at or above @\\x80@
validNonAscii :: Char -> Bool
validNonAscii c = Char.ord c .&. 0xFFFE /= 0xFFFE
{-# INLINE validNonAscii #-}

isDigitU :: Int -> Bool
isDigitU u = 48 <= u && u <= 57
{-# INLINE isDigitU #-}

isHexU :: Int -> Bool
isHexU u = isDigitU u || (65 <= u && u <= 70) || (97 <= u && u <= 102)
{-# INLINE isHexU #-}

-- | Line and column after the code units @[from, to)@.
advance :: A.Array -> Int -> Int -> Int -> Int -> (# Int, Int #)
advance arr from line0 col0 to = go from line0 col0
  where
    go !i !line !col
        | i >= to   = (# line, col #)
        | otherwise =
            let u = unitAt arr i
            in  if u == 10
                    then go (i + 1) (line + 1) 1
                else if u == 9
                    then go (i + 1) line (col + 8 - ((col - 1) `rem` 8))
                else if isCharStart u
                    then go (i + 1) line (col + 1)
                    else go (i + 1) line col

------------------------------------------------------------------------------
-- Lexer state

-- | An open interpolation: whether the text literal is single-quoted, and
-- how many record braces are open inside it
data Frame = Frame !Bool !Int

data LexState = LexState
    { lsEnv   :: !Buffer
    , lsEnd   :: !Int
    , lsOff   :: !Int
    , lsLine  :: !Int
    , lsCol   :: !Int
    , lsStack :: [Frame]
    }

-- | A lexing failure at a code-unit offset
data LexError = LexError !Int String

data Next = Next !Tok !LexState | NextError !Int String

{-| Skip any shebang lines and the leading whitespace.  Returns the header
    (the skipped text) and the state at the first token.
-}
initLexState :: FilePath -> Text -> Either LexError (Text, LexState)
initLexState file (TI.Text arr off len) =
    case shebangs off of
        Left err -> Left err
        Right i  ->
            case skipWhitespace arr end i of
                (# wsEnd, resume #)
                    | wsEnd < 0 -> Left (LexError resume "invalid whitespace or comment")
                    | otherwise ->
                        let (# line, col #) = advance arr off 1 1 resume
                        in  Right
                                ( slice env off wsEnd
                                , LexState env end resume line col []
                                )
  where
    end = off + len

    env = Buffer { bufferArray = arr, bufferFile = file }

    shebangs i
        | i + 1 < end && unitAt arr i == 35 && unitAt arr (i + 1) == 33 =
            case lineEnd (i + 2) of
                Just j  -> shebangs j
                Nothing -> Left (LexError i "invalid shebang line")
        | otherwise = Right i

    -- Offset after the end-of-line that terminates a line, if every
    -- character up to it is a @not-end-of-line@ character
    lineEnd j
        | j >= end  = Nothing
        | otherwise =
            let u = unitAt arr j
            in  if u == 10 then Just (j + 1)
                else if u == 13 then
                    if j + 1 < end && unitAt arr (j + 1) == 10
                        then Just (j + 2)
                        else Nothing
                else if u == 9 || (0x20 <= u && u < 0x80) then lineEnd (j + 1)
                else if u < 0x20 then Nothing
                else
                    let U.Iter c d = charAt arr j
                    in  if validNonAscii c then lineEnd (j + d) else Nothing

{-| Skip whitespace and comments starting at an offset.

    Returns @(# wsEnd, resume #)@: lexing resumes at @resume@, and the
    whitespace in the sense of the grammar's @whsp@ ends at @wsEnd@.  The two
    differ only for a final line comment without an end-of-line, which the
    grammar allows at the end of a file but not as part of @whsp@.

    A negative @wsEnd@ means that a comment is malformed at @resume@.
-}
skipWhitespace :: A.Array -> Int -> Int -> (# Int, Int #)
skipWhitespace arr end = go
  where
    go !i
        | i >= end  = (# i, i #)
        | otherwise =
            case unitAt arr i of
                32  -> go (i + 1)
                10  -> go (i + 1)
                9   -> go (i + 1)
                13  | i + 1 < end && unitAt arr (i + 1) == 10 -> go (i + 2)
                45  | i + 1 < end && unitAt arr (i + 1) == 45 -> lineComment i (i + 2)
                123 | i + 1 < end && unitAt arr (i + 1) == 45 -> blockComment (1 :: Int) (i + 2)
                _   -> (# i, i #)

    lineComment !start !j
        | j >= end  = (# start, j #)
        | otherwise =
            let u = unitAt arr j
            in  if u == 10 then go (j + 1)
                else if u == 13 then
                    if j + 1 < end && unitAt arr (j + 1) == 10
                        then go (j + 2)
                        else (# -1, j #)
                else if u == 9 || (0x20 <= u && u < 0x80) then lineComment start (j + 1)
                else if u < 0x20 then (# -1, j #)
                else
                    let U.Iter c d = charAt arr j
                    in  if validNonAscii c then lineComment start (j + d) else (# -1, j #)

    blockComment !depth !j
        | j >= end  = (# -1, j #)
        | otherwise =
            let u = unitAt arr j
            in  if u == 45 && j + 1 < end && unitAt arr (j + 1) == 125 then
                    if depth == 1 then go (j + 2) else blockComment (depth - 1) (j + 2)
                else if u == 123 && j + 1 < end && unitAt arr (j + 1) == 45 then
                    blockComment (depth + 1) (j + 2)
                else if u == 10 || u == 9 || (0x20 <= u && u < 0x80) then
                    blockComment depth (j + 1)
                else if u == 13 then
                    if j + 1 < end && unitAt arr (j + 1) == 10
                        then blockComment depth (j + 2)
                        else (# -1, j #)
                else if u < 0x20 then (# -1, j #)
                else
                    let U.Iter c d = charAt arr j
                    in  if validNonAscii c then blockComment depth (j + d) else (# -1, j #)

------------------------------------------------------------------------------
-- Tokens

-- | Lex the next token.
nextToken :: LexState -> Next
nextToken st@(LexState env end off _ _ stack)
    | off >= end =
        case stack of
            [] -> emit st TkEOF off stack
            _  -> NextError off "unterminated text literal"
    | otherwise =
        case alexScan (mkInput arr off end) 0 of
            AlexToken inp _ act -> action st act (inputOffset inp)
            AlexSkip inp _      -> NextError (inputOffset inp) "unexpected input"
            AlexEOF             -> emit st TkEOF off stack
            AlexError _         -> NextError off "unexpected character"
  where
    arr = bufferArray env

-- | Build a token ending at @tokenEnd@ and skip the whitespace after it.
emit :: LexState -> TokKind -> Int -> [Frame] -> Next
emit (LexState env end off line col _) kind tokenEnd stack =
    case advance arr off line col tokenEnd of
        (# eLine, eCol #) ->
            case skipWhitespace arr end tokenEnd of
                (# wsEnd, resume #)
                    | wsEnd < 0 -> NextError resume "invalid whitespace or comment"
                    | otherwise ->
                        case advance arr tokenEnd eLine eCol wsEnd of
                            (# wLine, wCol #) ->
                                case advance arr wsEnd wLine wCol resume of
                                    (# rLine, rCol #) ->
                                        Next
                                            (Tok kind off tokenEnd wsEnd line col eLine eCol wLine wCol env)
                                            (LexState env end resume rLine rCol stack)
  where
    arr = bufferArray env
{-# INLINE emit #-}

action :: LexState -> Act -> Int -> Next
action st@(LexState env end off _ _ stack) act matchEnd =
    case act of
        AFixed kind ->
            emit st kind matchEnd stack

        ABuiltin e name ->
            emit st (TkBuiltin e name) matchEnd stack

        ALabel ->
            emit st (TkLabel (Text.copy (slice env off matchEnd))) matchEnd stack

        AQuotedLabel ->
            emit st (TkLabel (Text.copy (slice env (off + 1) (matchEnd - 1)))) matchEnd stack

        ABraceL ->
            case stack of
                Frame single depth : frames ->
                    emit st TkBraceL matchEnd (Frame single (depth + 1) : frames)
                [] ->
                    emit st TkBraceL matchEnd stack

        ABraceR ->
            case stack of
                Frame single 0 : frames ->
                    case scanText single arr end matchEnd of
                        TextError i msg -> NextError i msg
                        TextDone j True t ->
                            emit st (TkTextMid t) j stack
                        TextDone j False t ->
                            emit st (TkTextEnd t) j frames
                Frame single depth : frames ->
                    emit st TkBraceR matchEnd (Frame single (depth - 1) : frames)
                [] ->
                    emit st TkBraceR matchEnd stack

        ADoubleQuote ->
            textLiteral False

        ASingleQuote ->
            textLiteral True

        APath ->
            subParser Expression.localOnly TkLocal

        AHttp schemeLength ->
            case runSubParser Token.httpRaw env off end of
                Just (url, j) -> emit st (TkUrl url) j stack
                Nothing       ->
                    let j = off + schemeLength
                    in  emit st (TkLabel (Text.copy (slice env off j))) j stack

        AEnv ->
            subParser Expression.env TkEnv

        AHash ->
            case Base16.decode (Text.Encoding.encodeUtf8 (slice env (off + 7) matchEnd)) of
                Right bytes
                    | Just digest <- Dhall.Crypto.sha256DigestFromByteString bytes ->
                        emit st (TkHash digest) matchEnd stack
                _ -> NextError off "invalid sha256 hash"

        ANumber ->
            number

        AHexNatural ->
            let j = scanWhile isHexU arr end matchEnd
                digits = slice env (off + 2) j
            in  emit st (TkNatural (Token.naturalFromHexadecimalDigits digits)) j stack

        ABinNatural ->
            let j = scanWhile isBinU arr end matchEnd
                digits = slice env (off + 2) j
            in  emit st (TkNatural (Token.naturalFromBinaryDigits digits)) j stack

        ASignedHex ->
            let j = scanWhile isHexU arr end matchEnd
                digits = slice env (off + 3) j
            in  emit st (TkInteger (applySign (Token.naturalFromHexadecimalDigits digits))) j stack

        ASignedBin ->
            let j = scanWhile isBinU arr end matchEnd
                digits = slice env (off + 3) j
            in  emit st (TkInteger (applySign (Token.naturalFromBinaryDigits digits))) j stack

        ABytes ->
            case Base16.decode (Text.Encoding.encodeUtf8 (slice env (off + 3) (matchEnd - 1))) of
                Right bytes -> emit st (TkBytes bytes) matchEnd stack
                Left _      -> NextError off "invalid bytes literal"

        ATemporal ->
            case runSnippet Expression.temporalLiteral (slice env off matchEnd) of
                Just e  -> emit st (TkTemporal e) matchEnd stack
                Nothing -> NextError off "invalid temporal literal"
  where
    arr = bufferArray env

    isBinU u = u == 48 || u == 49

    applySign :: Natural -> Integer
    applySign n
        | unitAt arr off == 45 = negate (fromIntegral n)
        | otherwise            = fromIntegral n

    subParser :: Combinators.Parser ImportType -> (ImportType -> TokKind) -> Next
    subParser p mk =
        case runSubParser p env off end of
            Just (importType, j) -> emit st (mk importType) j stack
            Nothing              -> NextError off "invalid import"

    textLiteral single =
        case scanText single arr end matchEnd of
            TextError i msg -> NextError i msg
            TextDone j True t ->
                emit st (TkTextBegin single t) j (Frame single 0 : stack)
            TextDone j False t
                | single    ->
                    emit st (TkText (toDoubleQuoted (Chunks [] t))) j stack
                | otherwise ->
                    emit st (TkText (Chunks [] t)) j stack

    number =
        let signed  = unitAt arr off == 43 || unitAt arr off == 45
            digits0 = if signed then off + 1 else off
            digits1 = scanWhile isDigitU arr end digits0
            fraction
                | digits1 + 1 < end
                , unitAt arr digits1 == 46
                , isDigitU (unitAt arr (digits1 + 1)) =
                    scanWhile isDigitU arr end (digits1 + 1)
                | otherwise = digits1
            exponent
                | fraction < end
                , let u = unitAt arr fraction
                , u == 101 || u == 69 =
                    let k = fraction + 1
                        k' | k < end && (unitAt arr k == 43 || unitAt arr k == 45) = k + 1
                           | otherwise = k
                    in  if k' < end && isDigitU (unitAt arr k')
                            then scanWhile isDigitU arr end k'
                            else fraction
                | otherwise = fraction
            digits = slice env digits0 digits1
        in  if exponent > digits1
                then
                    case runSnippet Token.doubleLiteral (slice env off exponent) of
                        Just d
                            | isInfinite d -> NextError off "double out of bounds"
                            | otherwise    -> emit st (TkDouble d) exponent stack
                        Nothing -> NextError off "invalid double literal"
            else if digits1 - digits0 > 1 && unitAt arr digits0 == 48
                then NextError off "Natural literals cannot have leading zeros"
            else if signed
                then emit st (TkInteger (applySign (Token.naturalFromDecimalDigits digits))) digits1 stack
                else emit st (TkNatural (Token.naturalFromDecimalDigits digits)) digits1 stack

scanWhile :: (Int -> Bool) -> A.Array -> Int -> Int -> Int
scanWhile predicate arr end = go
  where
    go !i
        | i < end && predicate (unitAt arr i) = go (i + 1)
        | otherwise                           = i
{-# INLINE scanWhile #-}

-- | Run a Megaparsec parser on the input starting at an offset, returning the
-- result and the offset where it stopped.
runSubParser :: Combinators.Parser a -> Buffer -> Int -> Int -> Maybe (a, Int)
runSubParser p env off end =
    case Text.Megaparsec.parse (Combinators.unParser parser) "" (slice env off end) of
        Right (a, TI.Text _ rest len)
            | len == 0  -> Just (a, end)
            | otherwise -> Just (a, rest)
        Left _ -> Nothing
  where
    parser = (,) <$> p <*> Combinators.Parser Text.Megaparsec.getInput

-- | Run a Megaparsec parser on the whole of a token's text.
runSnippet :: Combinators.Parser a -> Text -> Maybe a
runSnippet p t =
    case Text.Megaparsec.parse (Combinators.unParser (p <* Combinators.Parser Text.Megaparsec.eof)) "" t of
        Right a -> Just a
        Left _  -> Nothing

------------------------------------------------------------------------------
-- Text literals

data TextResult
    = TextDone !Int !Bool Text
    -- ^ Offset after the closing quotes or the opening of an
    --   interpolation, whether an interpolation follows, and the decoded
    --   text
    | TextError !Int String

{-| Scan the body of a text literal starting at an offset, up to and including
    the closing quotes or the start of the next interpolation.
-}
scanText :: Bool -> A.Array -> Int -> Int -> TextResult
scanText single arr end start
    | single    = singleQuoted [] start start
    | otherwise = doubleQuoted [] start start
  where
    unit i = if i < end then unitAt arr i else -1

    flush acc runStart i
        | i > runStart = TI.Text arr runStart (i - runStart) : acc
        | otherwise    = acc

    build acc runStart i =
        case flush acc runStart i of
            []  -> ""
            [t] -> t
            ts  -> Text.concat (reverse ts)

    nonAscii i k =
        let U.Iter c d = charAt arr i
        in  if validNonAscii c then k (i + d) else TextError i "invalid character in text literal"

    doubleQuoted acc !runStart !i
        | i >= end  = TextError i "unterminated text literal"
        | otherwise =
            let u = unitAt arr i
            in  if u == 34 then TextDone (i + 1) False (build acc runStart i)
                else if u == 36 then
                    if unit (i + 1) == 123
                        then TextDone (i + 2) True (build acc runStart i)
                        else doubleQuoted acc runStart (i + 1)
                else if u == 92 then escape (flush acc runStart i) (i + 1)
                else if 0x20 <= u && u < 0x80 then doubleQuoted acc runStart (i + 1)
                else if u < 0x20 then TextError i "invalid character in text literal"
                else nonAscii i (doubleQuoted acc runStart)

    escape acc j =
        let simple c = doubleQuoted (Text.singleton c : acc) (j + 1) (j + 1)
        in  case unit j of
                34  -> simple '"'
                36  -> simple '$'
                92  -> simple '\\'
                47  -> simple '/'
                98  -> simple '\b'
                102 -> simple '\f'
                110 -> simple '\n'
                114 -> simple '\r'
                116 -> simple '\t'
                117 ->
                    if unit (j + 1) == 123
                        then
                            let k = scanWhile isHexU arr end (j + 2)
                                significant = Text.dropWhile (== '0') (TI.Text arr (j + 2) (k - j - 2))
                                n = hexValue significant
                            in  if k > j + 2
                                    && unit k == 125
                                    && Text.length significant <= 6
                                    && n <= 0x10FFFD
                                    && Token.validCodepoint n
                                    then doubleQuoted (Text.singleton (Char.chr n) : acc) (k + 1) (k + 1)
                                    else TextError j "Invalid escape sequence"
                        else
                            let k = scanWhile isHexU arr (min end (j + 5)) (j + 1)
                                n = hexValue (TI.Text arr (j + 1) (k - j - 1))
                            in  if k == j + 5 && Token.validCodepoint n
                                    then doubleQuoted (Text.singleton (Char.chr n) : acc) k k
                                    else TextError j "Invalid escape sequence"
                _ -> TextError j "Invalid escape sequence"

    singleQuoted acc !runStart !i
        | i >= end  = TextError i "unterminated text literal"
        | otherwise =
            let u = unitAt arr i
            in  if u == 39 then
                    if unit (i + 1) == 39 then
                        if unit (i + 2) == 39 then
                            singleQuoted ("''" : flush acc runStart i) (i + 3) (i + 3)
                        else if unit (i + 2) == 36 && unit (i + 3) == 123 then
                            singleQuoted ("${" : flush acc runStart i) (i + 4) (i + 4)
                        else
                            TextDone (i + 2) False (build acc runStart i)
                    else singleQuoted acc runStart (i + 1)
                else if u == 36 then
                    if unit (i + 1) == 123
                        then TextDone (i + 2) True (build acc runStart i)
                        else singleQuoted acc runStart (i + 1)
                else if u == 13 then
                    if unit (i + 1) == 10
                        then singleQuoted acc runStart (i + 2)
                        else TextError i "invalid character in text literal"
                else if u == 9 || u == 10 || (0x20 <= u && u < 0x80) then
                    singleQuoted acc runStart (i + 1)
                else if u < 0x20 then TextError i "invalid character in text literal"
                else nonAscii i (singleQuoted acc runStart)

hexValue :: Text -> Int
hexValue = Text.foldl' (\n c -> n * 16 + Char.digitToInt c) 0

------------------------------------------------------------------------------
-- Benchmarking

-- | Lex a whole input and count the tokens.
lexTokenCount :: FilePath -> Text -> Either LexError Int
lexTokenCount file input =
    case initLexState file input of
        Left err        -> Left err
        Right (_, st0)  -> go 0 st0
  where
    go !n st =
        case nextToken st of
            NextError o msg -> Left (LexError o msg)
            Next t st'      ->
                case tokKind t of
                    TkEOF -> Right n
                    _     -> go (n + 1 :: Int) st'
}
