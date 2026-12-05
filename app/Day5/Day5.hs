{-# LANGUAGE InstanceSigs #-}

module Day5.Day5 where

import           Control.Monad             (replicateM)
import           Data.Char                 (intToDigit)
import           Data.Foldable             (fold)
import qualified Data.Set                  as Set
import           Numeric                   (showOct)
import           Parser                    (ParserT, bracket, char, choice, int,
                                            optional, parseFile, sepEndBy1,
                                            space, string)
import           ParserJourney.ParserError (ParseError)
import           Part                      (Part (..))

newtype Button
  = Button { press :: Int -> Int }

instance Semigroup Button where
    (<>) :: Button -> Button -> Button
    (Button f) <> (Button g) = Button (g . f)

instance Monoid Button where
  mempty :: Button
  mempty = Button id

button :: (Int -> Int) -> Button
button f = Button $ \display ->
  let n = f display
   in if n > 9999
      then display
      else n

app :: Int -> Button
app n = button $ \display
  -> if display == 0
        then n
        else display * 10 + n

mul :: Int -> Button
mul n = button $ \display
          -> display * n

dif :: Int -> Button
dif n = button $ \display
           -> display `div` n

bksp :: Button
bksp = dif 10

oct :: Button
oct = button $ \display
          -> read $ showOct display ""

replace :: Int -> Int -> Button
replace n n' = button $ \display
                 -> read $ map replaceDigit $ show display
  where
    replaceDigit :: Char -> Char
    replaceDigit c
      | c == intToDigit n = intToDigit n'
      | otherwise         = c

appOrReplace
  :: Monad m
  =>  ParserT String ParseError m Button
appOrReplace = do
  n <- int
  d <- optional $ string "->" *> int
  pure $ maybe (app n) (replace n) d

parseButton
  :: Monad m
  => ParserT String ParseError m Button
parseButton = bracket $ choice [
    mul <$ char '*' <*> int,
    dif <$ char '/' <*> int,
    oct <$ string "oct",
    bksp <$ string "bksp",
    appOrReplace
  ]

parseButtons :: FilePath -> IO [Button]
parseButtons file = fst
  <$> parseFile (parseButton `sepEndBy1` space) file

part1 :: [Button] -> Int
part1 = sum
  . Set.fromList
  . map ((`press` 0) . fold)
  . replicateM 3

bfs :: [Button] -> Set.Set Int
bfs buttons = go (Set.singleton 0) [0]
  where
    go visited [] = visited
    go visited (q:queue) =
      let next     = Set.fromList $ map (`press` q) buttons
          new      = next `Set.difference` visited
          visited' = visited `Set.union` new
        in go visited' (queue ++ Set.toList new)

part2 :: [Button] -> Int
part2 = sum . bfs

solve :: Part ->  IO ()
solve part = do
  buttons <- parseButtons "app/Day5/input.txt"
  print $ case part of
            Part1 -> part1 buttons
            Part2 -> part2 buttons
