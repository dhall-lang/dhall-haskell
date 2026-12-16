{
{-# LANGUAGE BangPatterns      #-}
{-# LANGUAGE CPP               #-}
{-# LANGUAGE OverloadedStrings #-}
-- GHC 8.10's bytecode interpreter cannot run unboxed tuples, so GHCi
-- compiles any module that enables the extension, plus every module it
-- depends on, to object code. Doctest on that compiler then cannot see
-- unexported names. Those builds use a boxed pair; GHC 9.2 and later run
-- the same operations as unboxed tuples.
#if __GLASGOW_HASKELL__ >= 902
{-# LANGUAGE MagicHash         #-}
{-# LANGUAGE PatternSynonyms   #-}
{-# LANGUAGE UnboxedTuples     #-}
#endif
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
import Dhall.Parser.Combinators (columnIncrement)
import Dhall.Parser.TokenType
import Dhall.Src       (Src)
import Dhall.Syntax
import Numeric.Natural (Natural)

import qualified Data.ByteString          as ByteString
import qualified Data.ByteString.Base16   as Base16
import qualified Data.Char                as Char
import qualified Data.Scientific          as Scientific
import qualified Data.Text                as Text
import qualified Data.Text.Array          as A
import qualified Data.Text.Encoding       as Text.Encoding
import qualified Data.Text.Internal       as TI
import qualified Data.Text.Unsafe         as U
import qualified Data.Time                as Time
import qualified Dhall.Crypto
import qualified Dhall.Map
import qualified Dhall.Parser.Token       as Token
}

$digit  = [0-9]
$hexdig = [0-9A-Fa-f]
$bindig = [01]
$alpha  = [A-Za-z]
$alnum  = [A-Za-z0-9]
$ident0 = [A-Za-z_]
$ident1 = [A-Za-z0-9_\-\/]
$quoted = [\x20-\x5F\x61-\x7E]
$posix  = [\x20-\x21\x23-\x3C\x3E-\x5B\x5D-\x7E]

$pathchar       = [\x21\x24-\x27\x2A\x2B\x2D\x2E\x30-\x3B\x3D\x40-\x5A\x5E-\x7A\x7C\x7E]
$quotedpathchar = [\x20\x21\x23-\x2E\x30-\x10FFFF]
$unreserved     = [A-Za-z0-9\x2D\x2E\x5F\x7E]
$subdelims      = [\x21\x24\x26\x27\x2A\x2B\x3B\x3D]

@date   = $digit{4} "-" $digit{2} "-" $digit{2}
@time   = $digit{2} ":" $digit{2} ":" $digit{2} ("." $digit+)?
@tzh    = [\+\-] $digit{2} ":" $digit{2}
@posixc = $posix | \\ [\"\\abfnrtv]

@path   = ("/" ($pathchar+ | \" $quotedpathchar+ \"))+

@pct        = \x25 $hexdig $hexdig
@pchar      = $unreserved | $subdelims | ":" | "@" | @pct
@userinfo   = ($unreserved | $subdelims | ":" | @pct)*
@h16        = $hexdig{1,4}
@decoctet   = $digit | [1-9] $digit | "1" $digit $digit | "2" [0-4] $digit | "25" [0-5]
@ipv4       = @decoctet "." @decoctet "." @decoctet "." @decoctet
@ls32       = @h16 ":" @h16 | @ipv4
@ipv6       = (@h16 ":"){6} @ls32
            | "::" (@h16 ":"){5} @ls32
            | @h16? "::" (@h16 ":"){4} @ls32
            | (@h16 (":" @h16){0,1})? "::" (@h16 ":"){3} @ls32
            | (@h16 (":" @h16){0,2})? "::" (@h16 ":"){2} @ls32
            | (@h16 (":" @h16){0,3})? "::" @h16 ":" @ls32
            | (@h16 (":" @h16){0,4})? "::" @ls32
            | (@h16 (":" @h16){0,5})? "::" @h16
            | (@h16 (":" @h16){0,6})? "::"
@ipvfuture  = [vV] $hexdig+ "." ($unreserved | $subdelims | ":")+
@domain     = $alnum+ ("-"+ $alnum+)* ("." $alnum+ ("-"+ $alnum+)*)* "."?
@host       = "[" (@ipv6 | @ipvfuture) "]" | @domain
@authority  = (@userinfo "@")? @host (":" $digit*)?
@url        = "http" "s"? "://" @authority ("/" @pchar*)* ("?" (@pchar | "/" | "?")*)?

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

"." @path           { ALocal }
".." @path          { ALocal }
"~" @path           { ALocal }
@path               { ALocal }
@url                { AUrl }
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
    | ALocal
    | AUrl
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

-- ASCII bytes that occupy one column and are neither newline nor tab.
isAsciiRun :: Int -> Bool
isAsciiRun u = u >= 0x20 && u < 0x80
{-# INLINE isAsciiRun #-}

-- Like 'isAsciiRun', but stops before a comment delimiter character.
isBlockRun :: Int -> Bool
isBlockRun u = isAsciiRun u && u /= 45 && u /= 123
{-# INLINE isBlockRun #-}

tabCol :: Int -> Int
tabCol col = col + 8 - ((col - 1) `rem` 8)
{-# INLINE tabCol #-}

spanUnits :: (Int -> Bool) -> A.Array -> Int -> Int -> Int
spanUnits predicate arr end = go
  where
    go !i
        | i < end && predicate (unitAt arr i) = go (i + 1)
        | otherwise                           = i
{-# INLINE spanUnits #-}

#if __GLASGOW_HASKELL__ >= 902
type Pair = (# Int, Int #)
pattern Pair :: Int -> Int -> Pair
pattern Pair x y = (# x, y #)
{-# INLINE Pair #-}
{-# COMPLETE Pair #-}
#else
data Pair = Pair !Int !Int
#endif

-- | Line and column after the code units @[from, to)@.
--
-- A run of bytes in @0x20@–@0x7F@ is one column each, so the column moves by
-- the length of the run.
advance :: A.Array -> Int -> Int -> Int -> Int -> Pair
advance arr from line0 col0 to = go from line0 col0
  where
    go !i !line !col
        | i >= to   = Pair line col
        | otherwise =
            let u = unitAt arr i
            in  if isAsciiRun u
                    then
                        let j = spanUnits isAsciiRun arr to i
                        in  go j line (col + (j - i))
                else if u == 10
                    then go (i + 1) (line + 1) 1
                else if u == 9
                    then go (i + 1) line (tabCol col)
                else if u < 128
                    then go (i + 1) line (col + 1)
                else if isCharStart u
                    then
                        let U.Iter c d = charAt arr i
                        in  go (i + d) line (col + columnIncrement c)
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
            let Pair sLine sCol = advance arr off 1 1 i
            in  case skipWhitespace arr end i sLine sCol of
                    Ws wsEnd resume _ _ rLine rCol
                        | wsEnd < 0 -> Left (LexError resume "invalid whitespace or comment")
                        | otherwise ->
                            Right
                                ( slice env off wsEnd
                                , LexState env end resume rLine rCol []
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

-- | Where whitespace ended, and the line and column there and at the resume point.
--
-- A negative 'wsOff' means the comment is malformed at 'wsNext'.
data Ws = Ws
    { wsOff      :: !Int
    , wsNext     :: !Int
    , wsLine     :: !Int
    , wsCol      :: !Int
    , wsNextLine :: !Int
    , wsNextCol  :: !Int
    }

{-| Skip whitespace and comments starting at an offset and a source position.

    Lexing resumes at 'wsNext', and the whitespace in the sense of the
    grammar's @whsp@ ends at 'wsOff'.  The two differ only for a final line
    comment without an end-of-line, which the grammar allows at the end of a
    file but not as part of @whsp@.

    Positions are tracked while scanning, including a bulk column update for a
    run of spaces.  Block comments skip a run that cannot contain @{-@ or @-}@.
-}
skipWhitespace :: A.Array -> Int -> Int -> Int -> Int -> Ws
skipWhitespace arr end i0 line0 col0 = go i0 line0 col0
  where
    go !i !line !col
        | i >= end  = here i line col
        | otherwise =
            case unitAt arr i of
                32 ->
                    let j = spanUnits (== 32) arr end i
                    in  go j line (col + (j - i))
                10 -> go (i + 1) (line + 1) 1
                9  -> go (i + 1) line (tabCol col)
                13 | i + 1 < end && unitAt arr (i + 1) == 10 ->
                    go (i + 2) (line + 1) 1
                45 | i + 1 < end && unitAt arr (i + 1) == 45 ->
                    lineComment i line col (i + 2) line (col + 2)
                123 | i + 1 < end && unitAt arr (i + 1) == 45 ->
                    blockComment (1 :: Int) (i + 2) line (col + 2)
                _ -> here i line col

    here i line col = Ws i i line col line col

    bad j = Ws (-1) j 0 0 0 0

    lineComment !wsAt !wsLn !wsCl !j !line !col
        | j >= end  = Ws wsAt j wsLn wsCl line col
        | otherwise =
            let u = unitAt arr j
            in  if u == 10 then go (j + 1) (line + 1) 1
                else if u == 13 then
                    if j + 1 < end && unitAt arr (j + 1) == 10
                        then go (j + 2) (line + 1) 1
                        else bad j
                else if u == 9 then
                    lineComment wsAt wsLn wsCl (j + 1) line (tabCol col)
                else if isAsciiRun u then
                    let k = spanUnits isAsciiRun arr end j
                    in  lineComment wsAt wsLn wsCl k line (col + (k - j))
                else if u < 0x20 then bad j
                else
                    let U.Iter c d = charAt arr j
                    in  if validNonAscii c
                            then lineComment wsAt wsLn wsCl (j + d) line (col + columnIncrement c)
                            else bad j

    blockComment !depth !j !line !col
        | j >= end  = bad j
        | otherwise =
            let u = unitAt arr j
            in  if u == 45 && j + 1 < end && unitAt arr (j + 1) == 125 then
                    if depth == 1
                        then go (j + 2) line (col + 2)
                        else blockComment (depth - 1) (j + 2) line (col + 2)
                else if u == 123 && j + 1 < end && unitAt arr (j + 1) == 45 then
                    blockComment (depth + 1) (j + 2) line (col + 2)
                else if u == 10 then
                    blockComment depth (j + 1) (line + 1) 1
                else if u == 9 then
                    blockComment depth (j + 1) line (tabCol col)
                else if u == 13 then
                    if j + 1 < end && unitAt arr (j + 1) == 10
                        then blockComment depth (j + 2) (line + 1) 1
                        else bad j
                else if isBlockRun u then
                    let k = spanUnits isBlockRun arr end j
                    in  blockComment depth k line (col + (k - j))
                else if isAsciiRun u then
                    blockComment depth (j + 1) line (col + 1)
                else if u < 0x20 then bad j
                else
                    let U.Iter c d = charAt arr j
                    in  if validNonAscii c
                            then blockComment depth (j + d) line (col + columnIncrement c)
                            else bad j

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
        Pair eLine eCol ->
            case skipWhitespace arr end tokenEnd eLine eCol of
                Ws wsEnd resume _ _ _ _
                    | wsEnd < 0 -> NextError resume "invalid whitespace or comment"
                Ws wsEnd resume wLine wCol rLine rCol ->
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

        ALocal ->
            emit st (TkLocal (decodeLocal (Text.copy (slice env off matchEnd)))) matchEnd stack

        AUrl ->
            emit st (TkUrl (decodeUrl (Text.copy (slice env off matchEnd)))) matchEnd stack

        AEnv ->
            emit st (TkEnv (decodeEnv (Text.copy (slice env (off + 4) matchEnd)))) matchEnd stack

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
            case decodeTemporal (slice env off matchEnd) of
                Just e  -> emit st (TkTemporal e) matchEnd stack
                Nothing -> NextError off "invalid temporal literal"
  where
    arr = bufferArray env

    isBinU u = u == 48 || u == 49

    applySign :: Natural -> Integer
    applySign n
        | unitAt arr off == 45 = negate (fromIntegral n)
        | otherwise            = fromIntegral n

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
                    let d = decodeDouble
                                (unitAt arr off == 45)
                                digits
                                (slice env (digits1 + 1) fraction)
                                (slice env (fraction + 1) exponent)
                    in  if isInfinite d
                            then NextError off "double out of bounds"
                            else emit st (TkDouble d) exponent stack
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

------------------------------------------------------------------------------
-- Decoding literals and imports matched by the automaton

{-| The value of a double literal from its sign, integer digits, fractional
    digits and exponent (each possibly empty).  The 'Scientific' is built
    exactly as "Dhall.Parser.Token" builds it, so the result is the same
    'Double'.
-}
decodeDouble :: Bool -> Text -> Text -> Text -> Double
decodeDouble negative integer fraction exponent
    | negative  = negate d
    | otherwise = d
  where
    d = Scientific.toRealFloat (Scientific.scientific coefficient (e - Text.length fraction))

    coefficient = decimal (integer <> fraction)

    e = case Text.uncons exponent of
        Nothing          -> 0
        Just ('-', rest) -> fromInteger (negate (decimal rest))
        Just ('+', rest) -> fromInteger (decimal rest)
        Just _           -> fromInteger (decimal exponent)

    decimal = Text.foldl' (\n c -> n * 10 + fromIntegral (Char.digitToInt c)) 0

-- | A local import such as @./a/\"b c\"/d@
decodeLocal :: Text -> ImportType
decodeLocal t
    | Just rest <- Text.stripPrefix ".." t = Local Parent (file rest)
    | Just rest <- Text.stripPrefix "." t  = Local Here (file rest)
    | Just rest <- Text.stripPrefix "~" t  = Local Home (file rest)
    | otherwise                            = Local Absolute (file t)
  where
    file rest = makeFile (map unquote (drop 1 (Text.splitOn "/" rest)))

    unquote c = case Text.stripPrefix "\"" c of
        Just inner -> Text.dropEnd 1 inner
        Nothing    -> c

makeFile :: [Text] -> File
makeFile components = case reverse components of
    file : directory -> File (Directory directory) file
    []               -> File (Directory []) ""

-- | A URL such as @https://user\@host:8080/a/b?query@
decodeUrl :: Text -> URL
decodeUrl t =
    URL
        { scheme    = scheme
        , authority = authority
        , path      = makeFile components
        , query     = fmap snd (Text.uncons queryPart)
        , headers   = Nothing
        }
  where
    (scheme, rest)
        | Just r <- Text.stripPrefix "https://" t = (HTTPS, r)
        | otherwise                               = (HTTP, Text.drop 7 t)

    (authority, afterAuthority) = Text.break (\c -> c == '/' || c == '?') rest

    (pathPart, queryPart) = Text.break (== '?') afterAuthority

    components = case Text.splitOn "/" pathPart of
        _ : components'@(_ : _) -> components'
        _                       -> [""]

-- | An environment variable after @env:@, either bare or quoted
decodeEnv :: Text -> ImportType
decodeEnv t = case Text.uncons t of
    Just ('"', quoted) -> Env (unescape (Text.dropEnd 1 quoted))
    _                  -> Env t
  where
    unescape s = case Text.break (== '\\') s of
        (before, after) -> case Text.uncons after of
            Nothing -> before
            Just (_, escaped) -> case Text.uncons escaped of
                Just (c, rest) -> before <> Text.singleton (escapeChar c) <> unescape rest
                Nothing        -> before

    escapeChar c = case c of
        'a' -> '\a'
        'b' -> '\b'
        'f' -> '\f'
        'n' -> '\n'
        'r' -> '\r'
        't' -> '\t'
        'v' -> '\v'
        _   -> c

{-| A temporal literal matched by one of the automaton's rules: a date, a
    time, a numeric time zone, or a date-time with an optional time zone, or a
    time with a time zone.  Fails for out-of-range fields.
-}
decodeTemporal :: Text -> Maybe (Expr Src Import)
decodeTemporal t
    | isDate t, Just (c, rest) <- Text.uncons (Text.drop 10 t), c == 'T' || c == 't' = do
        date <- decodeDate (Text.take 10 t)
        let (timeText, zoneText) = splitTime rest
        time <- decodeTime timeText
        if Text.null zoneText
            then return (record [ ("date", date), ("time", time) ])
            else do
                zone <- decodeZone zoneText
                return (record [ ("date", date), ("time", time), ("timeZone", zone) ])
    | isDate t =
        decodeDate t
    | Just (c, _) <- Text.uncons t, c == '+' || c == '-' =
        decodeZone t
    | otherwise = do
        let (timeText, zoneText) = splitTime t
        time <- decodeTime timeText
        if Text.null zoneText
            then return time
            else do
                zone <- decodeZone zoneText
                return (record [ ("time", time), ("timeZone", zone) ])
  where
    isDate s = Text.length s >= 10 && Text.index s 4 == '-'

    record fields = RecordLit (Dhall.Map.fromList [ (k, makeRecordField v) | (k, v) <- fields ])

    splitTime = Text.break (\c -> c == 'Z' || c == '+' || c == '-')

    number :: Num n => Text -> n
    number = Text.foldl' (\n c -> n * 10 + fromIntegral (Char.digitToInt c)) 0

    decodeDate s = do
        let year  = number (Text.take 4 s)
            month = number (Text.take 2 (Text.drop 5 s))
            day   = number (Text.take 2 (Text.drop 8 s))
        guardM (1 <= month && month <= 12 && 1 <= day && day <= 31)
        fmap DateLiteral (Time.fromGregorianValid year month day)

    decodeTime s = do
        let hour   = number (Text.take 2 s)
            minute = number (Text.take 2 (Text.drop 3 s))
            second = number (Text.take 2 (Text.drop 6 s))
            digits = Text.drop 9 s
        guardM (hour < (24 :: Int) && minute < (60 :: Int) && second < (60 :: Int))
        return
            (TimeLiteral
                (fromIntegral hour)
                (fromIntegral minute)
                (fromIntegral second)
                (number digits)
                (Text.length digits))

    decodeZone s
        | s == "Z" = return (TimeZoneLiteral (Time.TimeZone 0 False ""))
        | otherwise = do
            let hour   = number (Text.take 2 (Text.drop 1 s)) :: Int
                minute = number (Text.take 2 (Text.drop 4 s)) :: Int
                minutes = hour * 60 + minute
            guardM (hour < 24 && minute < 60)
            return
                (TimeZoneLiteral
                    (Time.TimeZone
                        (if Text.head s == '-' then negate minutes else minutes)
                        False
                        ""))

    guardM b = if b then Just () else Nothing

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
            -- A single slice shares the input array.  Copy it so a string
            -- literal does not keep the whole source alive.
            [t] -> Text.copy t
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
