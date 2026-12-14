module Dhall.LSP.Backend.Formatting
    ( formatExpr
    , formatExprWithHeader
    , cseOptionsFromServerConfig
    ) where

import Data.Text    (Text)
import Dhall.Core
    ( CSEOptions (..)
    , Expr
    , defaultCSEOptions
    , prettyWithCSE
    , cseAfterNormalization
    )
import Dhall.LSP.State (ServerConfig (..))
import Dhall.Parser (Header (..))
import Dhall.Pretty (ChooseCharacterSet (..), chooseCharsetOrUseDefault)
import Dhall.Src    (Src)

import qualified Dhall.Pretty
import qualified Prettyprinter             as Pretty
import qualified Prettyprinter.Render.Text as Pretty

cseOptionsFromServerConfig :: ServerConfig -> Maybe CSEOptions
cseOptionsFromServerConfig ServerConfig {..}
    | not cseEnabled = Nothing
    | otherwise =
        Just
            defaultCSEOptions
                { cseMinNodes = cseMinSize
                , cseNormalizeFirst = not cseBeforeNormalize
                }

-- | Pretty-print the given Dhall expression.
formatExpr
    :: Pretty.Pretty b
    => ChooseCharacterSet
    -> Maybe CSEOptions
    -> Expr Src b
    -> Text
formatExpr chosenCharacterSet cseOpts expr =
      Pretty.renderStrict
    . Dhall.Pretty.layout
    $ Dhall.Pretty.prettyCharacterSet charSet displayed
  where
    charSet = chooseCharsetOrUseDefault (Dhall.Pretty.detectCharacterSet expr) chosenCharacterSet
    displayed =
        prettyWithCSE (cseAfterNormalization cseOpts) expr

-- | Pretty-print the given Dhall expression, prepending the given a "header"
--   (usually consisting of comments and whitespace).
formatExprWithHeader
    :: Pretty.Pretty b
    => ChooseCharacterSet
    -> Maybe CSEOptions
    -> Expr Src b
    -> Header
    -> Text
formatExprWithHeader chosenCharacterSet cseOpts expr (Header header) =
    Pretty.renderStrict (Dhall.Pretty.layout doc)
  where
    charSet = chooseCharsetOrUseDefault (Dhall.Pretty.detectCharacterSet expr) chosenCharacterSet
    displayed =
        prettyWithCSE (cseAfterNormalization cseOpts) expr

    doc =
      Pretty.pretty header
        <> Dhall.Pretty.prettyCharacterSet charSet displayed
        <> "\n"
