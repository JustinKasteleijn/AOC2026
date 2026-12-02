module Day1.Day1 where

import           Data.List       (sortBy)
import qualified Data.Map.Strict as Map
import           Data.Ord        (comparing)
import           Parser
import           Part            (Part (..))
import           Prelude         hiding (lines)

parseDay1 :: FilePath -> IO (Map.Map Integer Int)
parseDay1 filename = do
  (integers, _) <- parseFile (lines1 integer) filename
  pure $ Map.fromListWith (+) [(x, 1) | x <- integers]

solve1 :: Part -> IO ()
solve1 part = do
  parsed <- Map.toList <$> parseDay1 "app/Day1/input.txt"
  let ordering = case part of
                    Part1 -> flip $ comparing snd
                    Part2 -> comparing snd
      top3 = take 3 $ sortBy ordering parsed
  case top3 of
    [x,y,z] -> print $ product [fst x, fst y, fst z]
    _       -> putStrLn "No solution"
