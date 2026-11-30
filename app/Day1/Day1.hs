module Day1.Day1 where

import           Parser
import           System.IO (readFile')

parse :: String -> ()
parse = do undefined

solve1 :: IO ()
solve1 = do
  content <- readFile' "app/Day1/test.txt"
  print content
