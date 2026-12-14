-- | Evaluation settings that stay on the call stack.
--
-- There is no process-wide memo table. 'ValId' and 'EnvId' remain only as
-- fields on values and environments until that wrapper is removed. Every id
-- is 0: nothing allocates one.
module Dhall.Eval.Run
    ( ValId (..)
    , EnvId (..)
    , EvalConfig (..)
    , EvalStats (..)
    , defaultEvalConfig
    ) where

import Data.Word (Word64)
import Dhall.Core.DAG (SharingMode (..))

-- | Placeholder identity. Always 'ValId' 0.
newtype ValId = ValId { unValId :: Word64 }
    deriving (Eq, Ord, Show)

-- | Placeholder environment identity. Always 'EnvId' 0.
newtype EnvId = EnvId { unEnvId :: Word64 }
    deriving (Eq, Ord, Show)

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
