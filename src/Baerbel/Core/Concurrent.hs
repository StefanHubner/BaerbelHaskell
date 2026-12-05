module Baerbel.Core.Concurrent where

import Data.Word ( Word64 )

-- Configuration gives seconds; waits take microseconds.
secondsToMicros :: Real a => a -> Int
secondsToMicros seconds = floor (realToFrac seconds * 1000000 :: Double)

-- The monotonic clock counts nanoseconds.
microsToNanos :: Int -> Word64
microsToNanos micros = fromIntegral micros * 1000

hasElapsed :: Int -> Word64 -> Word64 -> Bool
hasElapsed micros now before = now >= before && now - before >= microsToNanos micros

-- Carry the intended cadence forward; only a genuine stall rebases the clock.
frameSchedule :: Int -> Word64 -> Word64 -> (Int, Word64)
frameSchedule micros deadline now = (delay, due + period)
  where
    period = microsToNanos micros
    due | now > deadline && now - deadline > period = now
        | otherwise = deadline
    delay | due > now = fromIntegral ((due - now + 999) `div` 1000)
          | otherwise = 0
