{-# LANGUAGE OverloadedRecordDot #-}

module Day10.Day10 where

import           Data.Array
import qualified Data.Map.Strict           as Map
import           Data.Maybe                (mapMaybe)
import           Data.Sequence             (ViewL (..), (><))
import qualified Data.Sequence             as Seq
import qualified Data.Set                  as Set
import           Parser
import           ParserJourney.ParserError (ParseError)
import           ParserJourney.ParserInput (Position (..))

data Tile
  = Path
  | Crystal
  | Robot
  | Shelter
  deriving (Show, Eq)

data Coord = Coord {
    x :: !Int,
    y :: !Int
} deriving (Eq, Ord, Ix, Show)

instance Num Coord where
  Coord x y + Coord x' y' = Coord (x + x') (y + y')
  Coord x y - Coord x' y' = Coord (x - x') (y - y')
  Coord x y * Coord x' y' = Coord (x * x') (y * y')
  abs (Coord x y) = Coord (abs x) (abs y)
  signum (Coord x y) = Coord (signum x) (signum y)
  fromInteger n = Coord (fromInteger n) (fromInteger n)

newtype Grid a = Grid (Array Coord a)
  deriving Show

data Direction
  = North
  | South
  | East
  | West
  deriving (Show, Eq, Ord)

adj4 :: Coord -> [Coord]
adj4 pos =
    [ pos + Coord 0 1
    , pos + Coord 0 (-1)
    , pos + Coord 1 0
    , pos + Coord (-1) 0
    ]

neighbours :: Grid Tile -> Coord -> [(Coord, Tile)]
neighbours (Grid grid) pos = [
    (p, grid ! p)
    | p <- adj4 pos
    , inRange (bounds grid) p
  ]

parseGrids :: FilePath -> IO [Grid Tile]
parseGrids file = fst
  <$> parseFile (parseGrid `sepEndBy1` (newline *> newline)) file

parseGrid
  :: Monad m
  => ParserT String ParseError m (Grid Tile)
parseGrid = toGrid <$> lines1 parseLine

bfs :: Grid Tile -> Coord -> [Coord] -> Maybe Int
bfs (Grid grid) src dsts = go (Seq.singleton (src, 0)) (Set.singleton src)
  where
    go queue visited =
      case Seq.viewl queue of
        EmptyL -> Nothing
        (q, dist) :< rest
          | q `elem` dsts -> Just dist
          | otherwise ->
              let next =
                    [ n
                    | n <- adj4 q
                    , inRange (bounds grid) n
                    , grid ! n /= Crystal
                    , Set.notMember n visited
                    ]
                  visited' = foldr Set.insert visited next
                  queue' = rest Seq.>< Seq.fromList
                    [ (n, dist + 1) | n <- next ]
              in go queue' visited'

parseLine
  :: Monad m
  => ParserT String ParseError m [Tile]
parseLine = some parseCell

parseCell :: Monad m => ParserT String ParseError m Tile
parseCell = choice [
      Crystal <$ char '#',
      Path    <$ char '.',
      Shelter <$ char 'S',
      Robot   <$ char '@'
    ]

toGrid :: [[Tile]] -> Grid Tile
toGrid rows = Grid $
  array (Coord 0 0, Coord (width - 1) (height - 1))
    [ (Coord x' y', tile)
    | (y', row)  <- zip [0..] rows
    , (x', tile) <- zip [0..] row
    ]
  where
    height = length rows
    width  = length (head rows)

fst3 :: (a ,b, c) -> a
fst3 (x', _, _) = x'

snd3 :: (a, b, c) -> b
snd3 (_, y', _) = y'

thd3 :: (a, b, c) -> c
thd3 (_, _, z) = z

unwrap :: Grid a -> Array Coord a
unwrap (Grid g) = g

solve :: IO ()
solve = do
  grids       <- parseGrids "app/Day10/input.txt"
  let sourcess = [ [pos | (pos, Robot) <- assocs grid] | Grid grid <- grids]
  let destss = [ [pos | (pos, Shelter) <- assocs grid] | Grid grid <- grids]
  print $ product
          $ map (\(grid, sources, dests) -> sum $ mapMaybe (\src -> bfs grid src dests) sources) (zip3 grids sourcess destss)
