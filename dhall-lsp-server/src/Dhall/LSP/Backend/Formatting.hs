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
        Just defaultCSEOptions { cseMinNodes = cseMinSize }

-- | Pretty-print source text.  Does not eliminate common subexpressions.
formatExpr
    :: Pretty.Pretty b
    => ChooseCharacterSet
    -> Expr Src b
    -> Text
formatExpr chosenCharacterSet expr =
      Pretty.renderStrict
    . Dhall.Pretty.layout
    $ Dhall.Pretty.prettyCharacterSet charSet expr
  where
    charSet = chooseCharsetOrUseDefault (Dhall.Pretty.detectCharacterSet expr) chosenCharacterSet

-- | Pretty-print source text and keep the comment header in front of it.
--
-- Does not eliminate common subexpressions.
formatExprWithHeader
    :: Pretty.Pretty b
    => ChooseCharacterSet
    -> Expr Src b
    -> Header
    -> Text
formatExprWithHeader chosenCharacterSet expr (Header header) =
    Pretty.renderStrict (Dhall.Pretty.layout doc)
  where
    charSet = chooseCharsetOrUseDefault (Dhall.Pretty.detectCharacterSet expr) chosenCharacterSet

    doc =
      Pretty.pretty header
        <> Dhall.Pretty.prettyCharacterSet charSet expr
        <> "\n"
