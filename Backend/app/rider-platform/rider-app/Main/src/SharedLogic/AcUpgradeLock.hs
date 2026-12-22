module SharedLogic.AcUpgradeLock (withAcUpgradeLock) where

import qualified Domain.Types.Booking as DRB
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common

-- | The rider's AC writes on a booking take turns: the driver's accept, the fee dropped on reallocation, and the
-- "unanswered" mark. Each re-reads what it changes inside, so one that comes second sees what the first wrote.
-- A busy lock is waited for (about two seconds), since a callback that gave up would be lost.
withAcUpgradeLock :: (Redis.HedisFlow m r, MonadFlow m) => Id DRB.Booking -> m a -> m a
withAcUpgradeLock bookingId action = go (20 :: Int)
  where
    key = "AcUpgrade:Booking:" <> bookingId.getId
    go attemptsLeft =
      Redis.whenWithLockRedisAndReturnValue key 10 action >>= \case
        Right result -> pure result
        Left _
          | attemptsLeft > 0 -> threadDelayMilliSec 100 >> go (attemptsLeft - 1)
          | otherwise -> throwError (InternalError $ "AC upgrade lock busy for booking " <> bookingId.getId)
