{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}

{-# OPTIONS_GHC -Wno-orphans #-}

module Dhall.Syntax.Instances.Pretty
    ( pathCharacter
    , quotedPathCharacter
    ) where

import                Data.Text             (Text)
import {-# SOURCE #-} Dhall.Pretty.Internal
import                Dhall.Syntax.Const
import                Dhall.Syntax.Expr
import                Dhall.Syntax.Import
import                Dhall.Syntax.Var
import                Prettyprinter         (Doc, Pretty)

import qualified Data.Char
import qualified Data.Text
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import qualified Network.URI   as URI
import qualified Prettyprinter as Pretty

import qualified Data.ByteString as ByteString

instance Pretty Const where
    pretty = Pretty.unAnnotate . prettyConst

instance Pretty Var where
    pretty = Pretty.unAnnotate . prettyVar

-- | Generates a syntactically valid Dhall program
instance Pretty a => Pretty (Expr s a) where
    pretty = Pretty.unAnnotate . prettyExpr

instance Pretty Directory where
    pretty (Directory {..}) = foldMap prettyPathComponent (reverse components)

prettyPathComponent :: Text -> Doc ann
prettyPathComponent text
    | not (Data.Text.null text) && Data.Text.all pathCharacter text =
        "/" <> Pretty.pretty text
    | not (Data.Text.null text) && Data.Text.all quotedPathCharacter text =
        "/\"" <> Pretty.pretty text <> "\""
    | otherwise =
        -- Quoted paths cannot contain `"` or `/`.  Printing those characters
        -- raw would close the component early and can reparse as a different
        -- expression, so emit an unparseable empty quoted component instead.
        "/\"\""

instance Pretty File where
    pretty (File {..}) =
            Pretty.pretty directory
        <>  prettyPathComponent file

instance Pretty FilePrefix where
    pretty Absolute = ""
    pretty Here     = "."
    pretty Parent   = ".."
    pretty Home     = "~"

instance Pretty URL where
    pretty (URL {..}) =
            schemeDoc
        <>  "://"
        <>  Pretty.pretty (renderAuthority authority)
        <>  pathDoc
        <>  queryDoc
        <>  foldMap prettyHeaders headers
      where
        prettyHeaders h =
          " using (" <> Pretty.unAnnotate (Pretty.pretty h) <> ")"

        File {..} = path

        Directory {..} = directory

        pathDoc =
                foldMap prettyURIComponent (reverse components)
            <>  prettyURIComponent file

        schemeDoc = case scheme of
            HTTP  -> "http"
            HTTPS -> "https"

        queryDoc = case query of
            Nothing -> ""
            Just q  -> "?" <> Pretty.pretty q

prettyURIComponent :: Text -> Doc ann
prettyURIComponent text =
        Pretty.pretty $ URI.normalizeCase $ URI.normalizeEscape $ "/" <> Data.Text.unpack text

instance Pretty ImportType where
    pretty (Local prefix file) =
        Pretty.pretty prefix <> Pretty.pretty file

    pretty (Remote url) = Pretty.pretty url

    pretty (Env env) = "env:" <> prettyEnvironmentVariable env

    pretty Missing = "missing"

instance Pretty ImportHashed where
    pretty (ImportHashed  Nothing p) =
      Pretty.pretty p
    pretty (ImportHashed (Just h) p) =
      Pretty.group (Pretty.flatAlt long short)
      where
        long =
            Pretty.align
                (   Pretty.pretty p <> Pretty.hardline
                <>  "  sha256:" <> Pretty.pretty (show h)
                )

        short = Pretty.pretty p <> " sha256:" <> Pretty.pretty (show h)

instance Pretty Import where
    pretty (Import {..}) = Pretty.pretty importHashed <> Pretty.pretty suffix
      where
        suffix :: Text
        suffix = case importMode of
            RawText  -> " as Text"
            Location -> " as Location"
            Code     -> ""
            RawBytes -> " as Bytes"

{-| Returns `True` if the given `Char` is valid within an unquoted path
    component

    This is exported for reuse within the @"Dhall.Parser.Token"@ module
-}
pathCharacter :: Char -> Bool
pathCharacter c =
         '\x21' == c
    ||  ('\x24' <= c && c <= '\x27')
    ||  ('\x2A' <= c && c <= '\x2B')
    ||  ('\x2D' <= c && c <= '\x2E')
    ||  ('\x30' <= c && c <= '\x3B')
    ||  c == '\x3D'
    ||  ('\x40' <= c && c <= '\x5A')
    ||  ('\x5E' <= c && c <= '\x7A')
    ||  c == '\x7C'
    ||  c == '\x7E'

{-| Returns `True` if the given `Char` is valid within a quoted path component
-}
quotedPathCharacter :: Char -> Bool
quotedPathCharacter c =
        ('\x20' <= c && c <= '\x21')
    ||  ('\x23' <= c && c <= '\x2E')
    ||  ('\x30' <= c && c <= '\x10FFFF')

-- | Print a valid authority unchanged.  An invalid authority such as @b||@
-- would otherwise terminate the URL token and can reparse as an operator, so
-- encode characters outside the unreserved set.
renderAuthority :: Text -> Text
renderAuthority authority
    | validAuthority authority = authority
    | otherwise                = Text.concatMap encodeUnreserved authority
  where
    encodeUnreserved c
        | unreserved c = Text.singleton c
        | otherwise    = percentEncodeChar c

percentEncodeChar :: Char -> Text
percentEncodeChar c =
    mconcat (map encodeByte (ByteString.unpack (Encoding.encodeUtf8 (Text.singleton c))))
  where
    encodeByte byte =
        Text.pack
            [ '%'
            , hexDigit (byte `div` 16)
            , hexDigit (byte `mod` 16)
            ]

    hexDigit n
        | n < 10    = Data.Char.chr (Data.Char.ord '0' + fromIntegral n)
        | otherwise = Data.Char.chr (Data.Char.ord 'A' + fromIntegral n - 10)

unreserved :: Char -> Bool
unreserved c =
    alphaNum c || c == '-' || c == '.' || c == '_' || c == '~'

alpha :: Char -> Bool
alpha c = ('\x41' <= c && c <= '\x5A') || ('\x61' <= c && c <= '\x7A')

digit :: Char -> Bool
digit c = '\x30' <= c && c <= '\x39'

alphaNum :: Char -> Bool
alphaNum c = alpha c || digit c

hexdig :: Char -> Bool
hexdig c =
    digit c || ('\x41' <= c && c <= '\x46') || ('\x61' <= c && c <= '\x66')

subDelims :: Char -> Bool
subDelims c = c `elem` ("!$&'*+;=" :: String)

validAuthority :: Text -> Bool
validAuthority authority =
    case Text.breakOn "@" authority of
        (userinfo, rest)
            | Just hostPort <- Text.stripPrefix "@" rest ->
                validUserinfo userinfo && validHostPort hostPort
        _ ->
            validHostPort authority

validUserinfo :: Text -> Bool
validUserinfo = go
  where
    go text =
        case Text.uncons text of
            Nothing ->
                True
            Just ('%', rest) ->
                case Text.uncons rest of
                    Just (h1, rest1) ->
                        case Text.uncons rest1 of
                            Just (h2, rest2) ->
                                hexdig h1 && hexdig h2 && go rest2
                            Nothing ->
                                False
                    Nothing ->
                        False
            Just (c, rest) ->
                (unreserved c || subDelims c || c == ':') && go rest

validHostPort :: Text -> Bool
validHostPort hostPort =
    case Text.uncons hostPort of
        Just ('[', rest) ->
            case Text.breakOn "]" rest of
                (literal, after)
                    | Just portPart <- Text.stripPrefix "]" after ->
                        validIpLiteral literal && validOptionalPort portPart
                _ ->
                    False
        _ ->
            case Text.breakOnEnd ":" hostPort of
                (before, port)
                    | Just host <- Text.stripSuffix ":" before
                    , Text.all digit port ->
                        validHost host
                _ ->
                    validHost hostPort

validOptionalPort :: Text -> Bool
validOptionalPort "" = True
validOptionalPort port =
    case Text.uncons port of
        Just (':', digits) -> Text.all digit digits
        _                  -> False

validHost :: Text -> Bool
validHost host = validIpV4 host || validDomain host

validIpLiteral :: Text -> Bool
validIpLiteral t = validIpV6 t || validIpFuture t

validIpFuture :: Text -> Bool
validIpFuture t =
    case Text.uncons t of
        Just (v, rest)
            | v == 'v' || v == 'V' ->
                case Text.breakOn "." rest of
                    (hex, after)
                        | Just tail_ <- Text.stripPrefix "." after ->
                            not (Text.null hex)
                                && Text.all hexdig hex
                                && not (Text.null tail_)
                                && Text.all (\c -> unreserved c || subDelims c || c == ':') tail_
                    _ ->
                        False
        _ ->
            False

validDomain :: Text -> Bool
validDomain t0 =
    case Text.unsnoc stripped of
        Just (body, '.') -> validDomainLabels body
        _                -> validDomainLabels stripped
  where
    stripped = t0

    validDomainLabels t =
        case Text.splitOn "." t of
            []     -> False
            labels -> all validDomainLabel labels && not (any Text.null labels)

validDomainLabel :: Text -> Bool
validDomainLabel t =
    case Text.uncons t of
        Just (c, rest) | alphaNum c -> go rest
        _                           -> False
  where
    go text =
        case Text.uncons text of
            Nothing -> True
            Just (c, rest)
                | alphaNum c -> go rest
                | c == '-'   ->
                    let rest' = Text.dropWhile (== '-') rest
                    in  case Text.uncons rest' of
                            Just (c', rest'') | alphaNum c' -> go rest''
                            _                               -> False
                | otherwise  -> False

validIpV4 :: Text -> Bool
validIpV4 t =
    case Text.splitOn "." t of
        [a, b, c, d] -> all validDecOctet [a, b, c, d]
        _            -> False

validDecOctet :: Text -> Bool
validDecOctet t =
    case Text.unpack t of
        [c] -> digit c
        [c0, c1] ->
            '\x31' <= c0 && c0 <= '\x39' && digit c1
        ['1', c1, c2] -> digit c1 && digit c2
        ['2', '5', c2] ->
            '\x30' <= c2 && c2 <= '\x35'
        ['2', c1, c2] ->
            '\x30' <= c1 && c1 <= '\x34' && digit c2
        _ -> False

validIpV6 :: Text -> Bool
validIpV6 t
    | Text.null t = False
    | Text.isInfixOf ":::" t = False
    | otherwise =
        case Text.breakOn "::" t of
            (before, rest)
                | Just after <- Text.stripPrefix "::" rest ->
                    not (Text.isInfixOf "::" after)
                        && validH16Side before
                        && validCompressedTail after
                | otherwise ->
                    validUncompressed t
  where
    validUncompressed text =
        validIpV4 text
            || case splitH16 text of
                parts
                    | length parts == 8 ->
                        all validH16 parts
                    | length parts == 7 ->
                        case unsnoc parts of
                            Just (h16s, lastPart) ->
                                all validH16 h16s && validIpV4 lastPart
                            Nothing ->
                                False
                    | otherwise ->
                        False

    validCompressedTail "" = True
    validCompressedTail text =
        validIpV4 text
            || validH16Side text
            || case unsnoc (splitH16 text) of
                Just (h16s, lastPart) ->
                    all validH16 h16s && validIpV4 lastPart
                Nothing ->
                    False

    validH16Side "" = True
    validH16Side side = all validH16 (splitH16 side)

    splitH16 text
        | Text.null text = []
        | otherwise      = Text.splitOn ":" text

    validH16 h = not (Text.null h) && Text.length h <= 4 && Text.all hexdig h

    unsnoc []     = Nothing
    unsnoc xs     = Just (init xs, last xs)
