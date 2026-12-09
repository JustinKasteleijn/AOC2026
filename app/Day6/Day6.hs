module Day6.Day6 where

import           Data.Array                (assocs, (!))
import qualified Data.Graph                as G
import           Data.List                 (nub)
import qualified Data.Map.Strict           as M
import qualified Data.Set                  as S
import           Data.Tuple                (swap)
import           Parser
import           ParserJourney.ParserError (ParseError)

parseGraph :: FilePath ->  IO G.Graph
parseGraph file = do
  (edges, _) <- parseFile (lines1 parseEdge) file
  let (bounds, edges') = undirected edges
  pure $ G.buildG bounds edges'

parseEdge
  :: ParserT String ParseError IO (Int, Int, [Int])
parseEdge = do
  source <- int
  _      <- char '-'
  edges  <- int `sepBy0` char ','
  --liftIO $ putStrLn $ show source ++ " -> " ++ show edges
  pure (source, source, edges)

undirected :: [(Int, Int, [Int])] -> ((Int, Int), [(Int, Int)])
undirected content = ((minimum vs, maximum vs), es ++ map swap es)
  where
    es = [ (a, b) | (a, _, bs) <- content, b <- bs ]
    vs = [ a | (a, _, _) <- content ] ++ map snd es

corners :: G.Graph -> [Int]
corners graph =
    [v | (v, degree) <- assocs (G.outdegree graph), degree == 2]

bfs :: G.Graph -> [Int]
bfs graph = let c = corners graph
              in go (S.fromList c) c
  where
    go :: S.Set Int -> [Int] -> [Int]
    go _ []              = []
    go visited queue =
        let neighbours = nub [ n | q <- queue, n <- graph ! q, n `S.notMember` visited ]
            visited' = S.union visited (S.fromList neighbours)
          in queue ++ go visited' neighbours

part1 :: G.Graph -> Int
part1 = last . bfs

distFrom :: G.Graph -> Int -> M.Map Int Int
distFrom g s = go (M.singleton s 0) [s]
  where
    go m [] = m
    go m q  =
      let d    = m M.! head q + 1
          next = nub [ n | v <- q, n <- g ! v, n `M.notMember` m ]
      in go (foldr (`M.insert` d) m next) next

localCoords :: G.Graph -> Int -> (Int, Int)
localCoords g = \v -> let d0 = d0m M.! v
                          d1 = d1m M.! v
                          x  = (d0 - d1 + w) `div` 2
                      in (x, d0 - x)
  where
    cs  = corners g
    c0  = head cs
    d0m = distFrom g c0
    far = maximum [ d0m M.! c | c <- cs ]
    c1  = head [ c | c <- cs, c /= c0, d0m M.! c /= far ]
    d1m = distFrom g c1
    w   = d0m M.! c1

transforms :: [(Int, Int) -> (Int, Int)]
transforms =
  [ \p -> let (a, b) = f p in (sx * a, sy * b)
  | f <- [id, swap], sx <- [1, -1], sy <- [1, -1] ]

part2 :: G.Graph -> (Int, Int)
part2 g = head
  [ place (loc 2026)
  | t <- transforms
  , let loc      = t . localCoords g
        (x1, y1) = loc 1
        place (x, y) = (x - x1 + 47, y - y1 + 30)
  , place (loc 2) == (29, 59)
  , place (loc 3) == (56, 35)
  ]

solve :: IO ()
solve = do
  graph <- parseGraph "app/Day6/input.txt"
  print $ part1 graph
  print $ part2 graph
