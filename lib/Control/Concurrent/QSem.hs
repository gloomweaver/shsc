-- | Limits for how many threads do something at the same time.
module Control.Concurrent.QSem (QSem, newQSem, waitQSem, signalQSem) where

import Control.Concurrent.QSemN

-- | A number of units that threads take and give back.
newtype QSem = QSem QSemN

-- | Makes one with this many units.
newQSem :: Int -> IO QSem
newQSem n
  | n < 0 = ioError (userError "newQSem: Initial quantity must be non-negative")
  | otherwise = fmap QSem (newQSemN n)

-- | Gives a unit back.
signalQSem :: QSem -> IO ()
-- | Takes a unit, and waits while there is none. Use 'bracket_' with 'signalQSem', so that
-- the unit is given back in any case.
waitQSem :: QSem -> IO ()
waitQSem (QSem s) = waitQSemN s 1
signalQSem (QSem s) = signalQSemN s 1
