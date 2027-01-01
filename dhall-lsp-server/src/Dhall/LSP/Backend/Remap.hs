{-| Moving positions between the last text that parsed and the current buffer.

    While the buffer has a syntax error, navigation answers from the earlier
    text.  An edit shifts everything after it, so positions have to be
    translated, and anything the edit may have touched has no position at all.
-}
module Dhall.LSP.Backend.Remap
    ( Remap (..)
    , remapBetween
    ) where

import Data.Text (Text)

import Dhall.LSP.Backend.Diagnostics
    ( Position
    , Range (..)
    , offsetToPosition
    , positionToOffset
    )

import qualified Data.Text as Text

data Remap = Remap
    { toEarlier :: Position -> Maybe Position
    -- ^ Where a position of the current buffer was in the earlier text.
    , toCurrent :: Range -> Maybe Range
    -- ^ Where a span of the earlier text is now.
    }

-- | Treat everything between the longest common prefix and suffix of the two
--   texts as edited.
remapBetween :: Text -> Text -> Remap
remapBetween earlier current
    | earlier == current = Remap Just Just
    | otherwise = Remap{..}
  where
    earlierLength = Text.length earlier
    currentLength = Text.length current
    shared = min earlierLength currentLength

    prefix = commonPrefix earlier current

    suffix =
        min
            (shared - prefix)
            (commonPrefix (Text.reverse earlier) (Text.reverse current))

    commonPrefix a b =
        maybe 0 (\(same, _, _) -> Text.length same) (Text.commonPrefixes a b)

    toEarlier position
        | offset <= prefix =
            Just (offsetToPosition earlier offset)
        | offset >= currentLength - suffix =
            Just (offsetToPosition earlier (offset - currentLength + earlierLength))
        | otherwise =
            Nothing
      where
        offset = positionToOffset current position

    -- A span that touches the edit is dropped: the text next to a name
    -- decides where the name ends.
    toCurrent (Range from to)
        | end < prefix = Just (Range from to)
        | start > earlierLength - suffix =
            Just (Range (shift start) (shift end))
        | otherwise = Nothing
      where
        start = positionToOffset earlier from
        end = positionToOffset earlier to
        shift offset =
            offsetToPosition current (offset - earlierLength + currentLength)
