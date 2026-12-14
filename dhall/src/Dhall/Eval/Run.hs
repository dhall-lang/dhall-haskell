-- | Evaluation settings that stay on the call stack.
--
-- There is no process-wide memo table and no identity allocated for values
-- or environments.
module Dhall.Eval.Run
    ( EvalConfig (..)
    , EvalStats (..)
    , defaultEvalConfig
    ) where

import Data.Word (Word64)
import Dhall.Core.DAG (SharingMode (..))

data EvalConfig = EvalConfig
    { internSharing :: !SharingMode
    }

defaultEvalConfig :: EvalConfig
defaultEvalConfig = EvalConfig { internSharing = SharingOn }

-- | Wall time of one 'normalizeWithStats' call. Evaluation is lazy, so
-- 'evalNanos' is only the time to return a thunk and 'quoteNanos' includes
-- forcing that thunk.
data EvalStats = EvalStats
    { evalNanos  :: !Word64
    , quoteNanos :: !Word64
    } deriving (Eq, Show)
