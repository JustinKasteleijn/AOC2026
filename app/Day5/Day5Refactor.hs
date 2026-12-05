{-# LANGUAGE InstanceSigs #-}

module Day5.Day5Refactor where

import           Data.Char                 (intToDigit)
import           Data.Foldable             (Foldable (foldl'), fold)
import qualified Data.Sequence             as Seq
import qualified Data.Set                  as Set
import           Numeric                   (showOct)
import           Parser                    (ParserT, bracket, char, choice, int,
                                            optional, parseFile, sepEndBy1,
                                            spaces0, string)
import           ParserJourney.ParserError (ParseError)

newtype Button
  = Button {press :: Int -> Int}

instance Semigroup Button where
  (<>) :: Button -> Button -> Button
  (Button f) <> (Button g) = Button (g . f)

instance Monoid Button where
  mempty :: Button
  mempty = Button id

parseButtons :: FilePath -> IO [Button]
parseButtons file = fst
  <$> parseFile (parseButton `sepEndBy1` spaces0) file

parseButton
  :: Monad m
  => ParserT String ParseError m Button
parseButton = bracket
  $ choice [
      mul  <$ char '*' <*> int,
      div' <$ char '/' <*> int,
      oct  <$ string "oct",
      bksp <$ string "bksp",
      replaceOrApp
  ]
  where
    replaceOrApp = do
      n <- int
      d <- optional $ string "->" *> int
      pure $ maybe (app n) (replace n) d

button :: (Int -> Int) -> Button
button f = Button $ f `unless` (> 9999)
    where
      unless :: (a -> a) -> (a -> Bool) -> a -> a
      unless f' p x =
        let y = f' x
          in if p y
             then x
             else y

app :: Int -> Button
app n = button $ \display -> if display == 0
                                then n
                                else 10 * display + n

mul :: Int -> Button
mul n = button $ \display ->
                   display * n

div' :: Int -> Button
div' n = button $ \display ->
                   display `div` n

replace :: Int -> Int -> Button
replace x y = button $ \display ->
                       read $ map replaceChar (show display)
  where
    replaceChar :: Char -> Char
    replaceChar c
      | intToDigit x == c = intToDigit y
      | otherwise         = c

oct :: Button
oct = button $ \display ->
                 read $ showOct display ""

bksp :: Button
bksp = div' 10

part1 :: [Button] -> Int
part1 buttons = sum
    $ Set.fromList
    [ press (fold [x, y, z]) 0
    | x <- buttons,
      y <- buttons,
      z <- buttons
    ]

bfs :: [Button] -> Set.Set Int
bfs buttons = bfs' (Set.singleton 0) (Seq.singleton 0)
  where
    bfs' :: Set.Set Int -> Seq.Seq Int -> Set.Set Int
    bfs' visited queue = case Seq.viewl queue of
                            Seq.EmptyL -> visited
                            q Seq.:< rest ->
                                let next     = Set.fromList (map (`press` q) buttons)
                                    new      = next `Set.difference` visited
                                    visited' = visited `Set.union` new
                                    queue'   = foldl' (Seq.|>) rest new
                                  in bfs' visited' queue'

part2 :: [Button] -> Int
part2 = sum . bfs

solve :: IO ()
solve = do
  buttons <- parseButtons "app/Day5/input.txt"
  print $ part1 buttons
  print $ part2 buttons
