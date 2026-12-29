-- | The computing time of the program.
module System.CPUTime (getCPUTime, cpuTimePrecision) where

foreign import ccall "clock" c_clock :: IO Int

-- | The computing time used so far, in picoseconds. A second is @10 ^ 12@.
getCPUTime :: IO Integer
getCPUTime = fmap ((* 1000000) . toInteger) c_clock

cpuTimePrecision :: Integer
cpuTimePrecision = 1000000
