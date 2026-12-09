-- | Deterministic allocation measurement for regression
-- tests: bytes allocated by the mutator while running an
-- action, from RTS statistics. Allocation counts are a
-- property of the program and input, independent of
-- machine speed. The test suite runs with @+RTS -T@ so
-- statistics are collected.
module AllocMeasure (allocatedDuring) where

import Control.Exception (evaluate)
import GHC.Stats (allocated_bytes, getRTSStats)
import System.Mem (performMajorGC)

-- | Run an action, force its result, and return the
-- result with the bytes allocated while running it.
-- RTS allocation statistics are snapshot at garbage
-- collections, so a major GC brackets the measurement
-- on both sides.
allocatedDuring :: IO a -> IO (a, Integer)
allocatedDuring act = do
  performMajorGC
  before <- getRTSStats
  result <- act >>= evaluate
  performMajorGC
  after <- getRTSStats
  pure
    ( result
    , toInteger (allocated_bytes after) - toInteger (allocated_bytes before)
    )
