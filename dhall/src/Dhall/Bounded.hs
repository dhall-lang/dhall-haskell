{-| Pretty-printing and normalization with independent limits.

    The three limits combine freely; each one that is omitted is not applied.

    Quote limits, the renderer, and work limits have separate contracts.
    Quoting may stop after about @--max-output-size@ UTF-8 bytes of estimated
    syntax.  'QuotedCut' reports that cutoff without an expression.  The
    renderer owns the real output size.  Allocation and time limits cancel
    work and yield no partial normal form.

    '--max-output-size' counts UTF-8 bytes of the unstyled rendered text.
    Prettyprinter annotations do not consume the budget.  A newline is one
    byte and each indent space is one byte.  A complete rendering is returned
    only when it fits.  A truncated rendering ends with @…@ and, including
    that marker, does not exceed the cap.  If the cap is smaller than @…@
    (three bytes) and the document does not fit, the truncated text is empty.
    A quote cutoff uses the same marker through 'cutoffDisplay'.  The CLI
    still writes a trailing newline after that text; the newline is outside
    the cap, matching a complete rendering.

    @--max-allocation@ and @--max-evaluation-time@ abort the work with no
    partial normal form.  Publication of a finished document happens after
    those limits have been released.

    The time limit is a watcher thread.  It can interrupt pure type-checking,
    normalization, and pretty-printing only when the program is linked against
    the threaded runtime.  The @dhall@ executable and @dhall-lsp-server@ are.
    On the non-threaded runtime the watcher stays asleep for as long as that
    work keeps the capability busy, so the limit does not fire.
-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Dhall.Bounded
    ( Bound(..)
    , Quoted(..)
    , WorkLimit(..)
    , normalizeCapped
    , normalizeLimited
    , prettyBounded
    , boundLayout
    , cutoffDisplay
    , utf8Bytes
    , runLimited
    , withAllocationLimit
    ) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, takeMVar, tryPutMVar)
import Control.DeepSeq (NFData, force)
import Control.Exception
    ( AsyncException (ThreadKilled)
    , SomeException
    , bracket_
    , evaluate
    , finally
    , fromException
    , mask
    , throwIO
    , try
    )
import Control.Monad (void)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Void (Void)
import Dhall.Core (Expr)
import Dhall.Eval (Quoted(..))
import Dhall.Pretty.Internal (layout)
import GHC.Conc
    ( disableAllocationLimit
    , enableAllocationLimit
    , setAllocationCounter
    )
import GHC.IO.Exception (AllocationLimitExceeded (..))
import Prettyprinter (Doc)

import qualified Data.ByteString as ByteString
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import qualified Dhall.Core as Core
import qualified Dhall.Eval as Eval
import qualified Prettyprinter as Pretty

-- | Whether a rendered document fit in the output budget.
data Bound a
    = Complete a
    | Truncated a
    deriving (Eq, Show)

-- | Which work limit stopped normalization.  There is no partial normal form.
data WorkLimit
    = AllocationExceeded
    | TimeExceeded
    deriving (Eq, Show)

-- | UTF-8 byte length of a text.
utf8Bytes :: Text -> Int
utf8Bytes = ByteString.length . Encoding.encodeUtf8

ellipsis :: Text
ellipsis = "…"

ellipsisBytes :: Int
ellipsisBytes = 3

-- | Text shown when quoting stopped before a complete result.
--
--   The marker is omitted when it does not fit in the cap.  'Nothing' means
--   there is no cap, so the marker is returned in full.
cutoffDisplay :: Maybe Int -> Text
cutoffDisplay Nothing =
    ellipsis
cutoffDisplay (Just maxBytes)
    | maxBytes < ellipsisBytes =
        Text.empty
    | otherwise =
        ellipsis

-- | Normalize @expression@ on the current thread.
--
--   When output bytes are given, quoting stops once its estimate of rendered
--   text reaches that size, returning 'QuotedCut' if it cannot finish.
--   Without an output cap, the result is always 'QuotedComplete'.
--   This does not apply an allocation or time limit.
normalizeCapped
    :: forall a s t. (Eq a, NFData a)
    => Maybe Int
    -> Expr s a
    -> IO (Quoted (Expr t a))
normalizeCapped outputBytes expression = do
    forced <- evaluate (force quoted)
    return (Core.renote <$> forced)
  where
    quoted :: Quoted (Expr Void a)
    quoted = case outputBytes of
        Nothing ->
            QuotedComplete (Core.normalize expression)
        Just nbytes ->
            Eval.quoteBounded
                nbytes
                Eval.EmptyNames
                (Eval.eval Eval.Empty (Core.denote expression))

-- | Enable the allocation limit for one action on the current thread.
--
--   'Nothing' leaves the limit unset.  A non-positive budget is already
--   exceeded.  The limit is cleared again when the action ends, including
--   when it is interrupted.
withAllocationLimit :: Maybe Int64 -> IO a -> IO a
withAllocationLimit Nothing action = action
withAllocationLimit limit@(Just bytes) action
    | bytes <= 0 = throwIO AllocationLimitExceeded
    | otherwise = bracket_ (armAllocationLimit limit) disarmAllocationLimit action

-- | Turn the per-thread allocation limit on.  A missing budget does nothing.
-- A non-positive budget is already exceeded.
armAllocationLimit :: Maybe Int64 -> IO ()
armAllocationLimit Nothing = return ()
armAllocationLimit (Just bytes)
    | bytes <= 0 = throwIO AllocationLimitExceeded
    | otherwise = do
        setAllocationCounter bytes
        enableAllocationLimit

-- | Turn the allocation limit off before any further allocation.
--
-- After 'AllocationLimitExceeded' the RTS restores only a small grace, about
-- 100KB ('+RTS -xq').  The test suite is not linked with @-rtsopts@, so it
-- cannot raise that grace.  Reporting the outcome allocates, and a further
-- chunk on Windows can be larger than what remains of the grace.  The second
-- exception is raised outside the handler that was supposed to catch the
-- first one.  The counter is raised before the flag is cleared so that check
-- cannot fire in between.
disarmAllocationLimit :: IO ()
disarmAllocationLimit = do
    setAllocationCounter maxBound
    disableAllocationLimit

-- | Normalize @expression@.
--
--   'Nothing' for a limit means that limit is not applied, so any combination
--   of the three is allowed.  A non-positive allocation or timeout is already
--   exceeded.  The allocation limit applies only while normalizing.  The time
--   limit applies only to this call; the CLI also wraps type-checking and
--   rendering in 'runLimited' so @--max-evaluation-time@ covers them too.
normalizeLimited
    :: (Eq a, NFData a)
    => Maybe Int64
    -> Maybe Int
    -> Maybe Int
    -> Expr s a
    -> IO (Either WorkLimit (Quoted (Expr t a)))
normalizeLimited allocationBytes timeoutMicros outputBytes expression
    | exceeds allocationBytes = return (Left AllocationExceeded)
    | exceeds timeoutMicros = return (Left TimeExceeded)
    | otherwise =
        runLimited allocationBytes timeoutMicros
            (normalizeCapped outputBytes expression)
  where
    exceeds Nothing = False
    exceeds (Just n) = n <= 0

-- | Render a document, stopping after @maxBytes@ UTF-8 bytes.
--
--   A truncated rendering ends with @…@ when that marker fits in the cap.
--   Layout is walked only far enough to decide whether the document fits
--   and to keep a UTF-8 prefix for the truncated form.
prettyBounded :: Int -> Doc ann -> Bound Text
prettyBounded maxBytes = boundLayout maxBytes . layout

-- | Apply the unstyled byte cap to a layout that can also be used for
-- styled output if it fits.
boundLayout :: Int -> Pretty.SimpleDocStream ann -> Bound Text
boundLayout maxBytes stream =
    case collectPrefix maxBytes stream of
        (text, False) ->
            Complete text
        (text, True) ->
            Truncated (truncateUtf8 maxBytes text)

-- | Collect a UTF-8 prefix of at most @maxBytes@ bytes.  The 'Bool' is
-- 'True' when the document continues past that prefix.
collectPrefix :: Int -> Pretty.SimpleDocStream ann -> (Text, Bool)
collectPrefix maxBytes stream =
    go (max 0 maxBytes) stream []
  where
    finish acc = Text.concat (reverse acc)

    go _ Pretty.SFail acc =
        (finish acc, True)
    go _ Pretty.SEmpty acc =
        (finish acc, False)
    go n (Pretty.SAnnPush _ rest) acc =
        go n rest acc
    go n (Pretty.SAnnPop rest) acc =
        go n rest acc
    go 0 rest acc =
        (finish acc, continues rest)
    go n (Pretty.SChar c rest) acc =
        emit (Text.singleton c) n rest acc
    go n (Pretty.SText _ txt rest) acc =
        emit txt n rest acc
    go n (Pretty.SLine indent rest) acc =
        emit ("\n" <> Text.replicate indent " ") n rest acc

    emit txt n rest acc =
        let width = utf8Bytes txt
        in if width <= n
            then go (n - width) rest (txt : acc)
            else (finish acc <> takeUtf8Bytes n txt, True)

continues :: Pretty.SimpleDocStream ann -> Bool
continues Pretty.SEmpty =
    False
continues Pretty.SFail =
    True
continues (Pretty.SAnnPush _ rest) =
    continues rest
continues (Pretty.SAnnPop rest) =
    continues rest
continues _ =
    True

truncateUtf8 :: Int -> Text -> Text
truncateUtf8 maxBytes text
    | maxBytes < ellipsisBytes =
        Text.empty
    | otherwise =
        takeUtf8Bytes (maxBytes - ellipsisBytes) text <> ellipsis

takeUtf8Bytes :: Int -> Text -> Text
takeUtf8Bytes budget text =
    Text.pack (go budget (Text.unpack text))
  where
    go _ [] =
        []
    go n (c : cs)
        | width > n =
            []
        | otherwise =
            c : go (n - width) cs
      where
        width = utf8CharBytes c

utf8CharBytes :: Char -> Int
utf8CharBytes c
    | c <= '\x7F' = 1
    | c <= '\x7FF' = 2
    | c <= '\xFFFF' = 3
    | otherwise = 4

-- | 'Left' means the allocation limit or the timeout fired.
--
--   'Nothing' for a limit means that limit is not applied.  The worker and
--   watcher are stopped when this call returns, including when the caller is
--   cancelled while waiting for the result.
runLimited :: Maybe Int64 -> Maybe Int -> IO a -> IO (Either WorkLimit a)
runLimited (Just bytes) _ _ | bytes <= 0 = return (Left AllocationExceeded)
runLimited _ (Just micros) _ | micros <= 0 = return (Left TimeExceeded)
runLimited allocation timeoutMicros action = mask $ \restore -> do
    box <- newEmptyMVar
    worker <- forkIO $ restore $ do
        -- 'bracket_' clears the limit inside the handler, before 'try'
        -- builds its result.  Leaving the limit armed across that allocation
        -- is what killed the worker on Windows and left this thread blocked
        -- on 'box'.
        outcome <- try $ bracket_
            (armAllocationLimit allocation)
            disarmAllocationLimit
            action
        void $ tryPutMVar box $ case outcome of
            Right value ->
                Got value
            Left (err :: SomeException)
                | Just AllocationLimitExceeded <- fromException err ->
                    Stop AllocationExceeded
                | Just ThreadKilled <- fromException err ->
                    Stop TimeExceeded
                | otherwise ->
                    Crash err
    watcher <- case timeoutMicros of
        Nothing -> return Nothing
        Just micros -> fmap Just $ forkIO $ restore $ do
            threadDelay micros
            void $ tryPutMVar box (Stop TimeExceeded)
            killThread worker
    let cleanup = do
            killThread worker
            mapM_ killThread watcher
    finally
        (do result <- restore (takeMVar box)
            case result of
                Got value -> return (Right value)
                Stop reason -> return (Left reason)
                Crash err -> throwIO err)
        cleanup

data Box a = Got a | Stop WorkLimit | Crash SomeException
