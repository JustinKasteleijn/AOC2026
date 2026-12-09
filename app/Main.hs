module Main where

import           Day8.Day8
import           Part           (Part (..))
import           System.CPUTime
import           Text.Printf

main :: IO ()
main = do
  s <- getCPUTime
  solve
  e <- getCPUTime

  let elapsed = fromIntegral (e - s) / 1e12 :: Double
  printf "Execution time: %.3f seconds\n" elapsed
