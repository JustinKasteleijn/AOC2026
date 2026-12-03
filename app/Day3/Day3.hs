{-# LANGUAGE OverloadedRecordDot #-}

module Day3.Day3 where

import           Control.Applicative       hiding (many, some)
import qualified Data.HashSet              as HS
import           Linear.V2                 (V2 (..))
import           Parser                    (ParserT, char, getPosition, newline,
                                            parseFile, sepBy1, some)
import           ParserJourney.ParserError (ParseError)
import           ParserJourney.ParserInput (Position (Position), pos)

parse'' :: FilePath -> IO (HS.HashSet (V2 Int), Position)
parse'' file = do
  (cells, state) <- parseFile (some parseCell `sepBy1` newline) file
  pure (HS.fromList (concatMap concat cells), state.pos)

parseCell :: Monad m => ParserT String ParseError m [V2 Int]
parseCell = [] <$ char '.'
  <|> do
    _            <- char '#'
    Position y x <- getPosition
    pure [V2 (y - 1) (x - 1)]

part1 :: HS.HashSet (V2 Int) -> (Int, Int) -> Int
part1 hs (y, x) = length [()
    | p@(V2 j i) <- HS.toList hs
    , d <- [1.. min x y  - max i j]
    , HS.member (V2 (j + d) i) hs
    , HS.member (V2 j (i + d)) hs
    , HS.member (p + V2 d d) hs
  ]

part2 :: HS.HashSet (V2 Int) -> (Int, Int) -> Int
part2 hs (y, x) = length
  [ ()
  | p@(V2 j i) <- HS.toList hs
  , d  <- [1 .. min y x - j]
  , d' <- [0 .. min j (min y x - i - d)]
  , let u = V2 d d'
  , let v = V2 (-d') d
  , HS.member (p + u) hs
  , HS.member (p + u + v) hs
  , HS.member (p + v) hs
  ]

solve :: IO ()
solve = do
  (content, Position y x) <- parse'' "app/Day3/input.txt"
  print $ "part 1: " ++ show (part1 content (y, x))
  print $ "part 2: " ++ show (part2 content (y, x))
