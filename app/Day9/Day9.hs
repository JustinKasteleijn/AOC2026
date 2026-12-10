module Day9.Day9 where

import           Data.Array (Array, array, assocs, bounds, (!))
import           Data.Bits
import           Data.Int   (Int64)
import           Data.List  (elemIndex, find, foldl')
import           Data.Maybe (fromMaybe)

type Position = (Int, Int)
type Domain = Int
type Board = Array (Int, Int) Domain

-- Shape bits: | - F 7 L J #
shapes :: String
shapes = "|-F7LJ#"

dirs :: [Position]
dirs = [(0, -1), (1, 0), (0, 1), (-1, 0)]

links :: [Domain]
links =
  map (foldl' (.|.) 0 . map shapeBit) ["|LJ", "-FL", "|F7", "-7J"]
  where
    shapeBit c = bit (shapeIndex c)

shapeIndex :: Char -> Int
shapeIndex c =
  fromMaybe (error ("Unknown shape: " ++ [c])) (elemIndex c shapes)

cost :: [Int64]
cost = [2, 3, 5, 7, 11, 13]

wall :: Domain
wall = bit 6

allShapes :: Domain
allShapes = wall - 1


parseTile :: Char -> Domain
parseTile '.' = allShapes
parseTile c   = bit (shapeIndex c)

parse :: [String] -> Board
parse rows
  | null rows = error "Empty board"
  | any ((/= width) . length) rows = error "Non-rectangular board"
  | otherwise =
      array ((0, 0), (height - 1, width - 1))
        [ ((y, x), parseTile c)
        | (y, row) <- zip [0..] rows
        , (x, c)   <- zip [0..] row
        ]
  where
    height = length rows
    width  = length (head rows)


next :: Position -> Int -> Position
next (x, y) d =
  let (dx, dy) = dirs !! d
  in (x + dx, y + dy)

at :: Board -> Position -> Domain
at board (x, y)
  | y < minY || y > maxY = wall
  | x < minX || x > maxX = wall
  | otherwise            = board ! (y, x)
  where
    ((minY, minX), (maxY, maxX)) = bounds board


revise :: Board -> Position -> Domain
revise board p =
  foldl' reviseDirection (at board p) [0..3]
  where
    reviseDirection dom d =
      let neighbour = at board (next p d)
          back      = links !! ((d + 2) `mod` 4)

          allowed =
            (if neighbour .&. back /= 0
                then links !! d
                else 0)
            .|.
            (if neighbour .&. complement back /= 0
                then complement (links !! d)
                else 0)

      in dom .&. allowed

fixpoint :: Eq a => (a -> a) -> a -> a
fixpoint f x =
  let x' = f x
  in if x == x'
       then x
       else fixpoint f x'


imapBoard :: (Position -> Domain -> Domain) -> Board -> Board
imapBoard f board =
  array (bounds board)
    [ (index, f (x, y) value)
    | (index@(y, x), value) <- assocs board
    ]


propagate :: Board -> Board
propagate =
  fixpoint (\board  -> imapBoard (\p _ -> revise board p) board)


score :: Board -> Int64
score board =
  sum
    [ tileScore x y domain
    | ((y, x), domain) <- assocs board
    ]
  where
    tileScore x y domain
      | popCount domain == 1 && domain /= wall =
          cost !! countTrailingZeros domain
            * fromIntegral (1 + y + 1000 * x)
      | otherwise = 0


part1 :: Board -> Int64
part1 = score


forced :: Board -> Position -> [Int]
forced board p =
  [ d
  | let domain = at board p
  , domain /= wall
  , d <- [0..3]
  , domain .&. complement (links !! d) == 0
  ]


isEnd :: Board -> Position -> Bool
isEnd board p =
  length (forced board p) == 1


otherEnd :: Board -> Position -> Position
otherEnd board start =
  fromMaybe (error "Could not find other endpoint") $
    find (isEnd board) positions
  where
    positions =
      map snd (tail (iterate step (start, start)))

    step (prev, cur) =
      let neighbours =
            map (next cur) (forced board cur)

          nextPosition =
            fromMaybe (error "Broken chain") $
              find (/= prev) neighbours

      in (cur, nextPosition)


prune :: Board -> Board
prune board =
  imapBoard pruneTile board
  where
    pruneTile p domain
      | not (isEnd board p) = domain
      | otherwise =
          let endpoint = otherEnd board p

              direction =
                find (\d -> next p d == endpoint) [0..3]

          in case direction of
               Nothing -> domain
               Just d  -> domain .&. complement (links !! d)


part2 :: Board -> Int64
part2 =
  score . fixpoint (propagate . prune)


solve :: IO ()
solve = do
  content <- lines <$> readFile "app/Day9/input.txt"
  let board = propagate (parse content)
  print (part1 board, part2 board)
