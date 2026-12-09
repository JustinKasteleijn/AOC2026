module Day7.Day7 where

import qualified Data.Map.Strict           as M
import           Linear.V2                 (V2 (..))
import           Parser
import           ParserJourney.ParserError

type Graph = M.Map String Location

data Location
  = From (V2 Int) String
  | Between String String
  | At (V2 Int)
  deriving (Show)

parseGraph :: IO Graph
parseGraph = M.fromList . fst
  <$> parseFile (lines1 parseEdge) "app/Day7/input.txt"

parseEdge
  :: Monad m
  => ParserT String ParseError m (String, Location)
parseEdge = choice [
    parseAt,
    parseBetween,
    parseFrom
  ]

parseFrom
  :: Monad m
  => ParserT String ParseError m (String, Location)
parseFrom = (,)
  <$> letter1
  <*  string " is "
  <*> (From <$> parseV2
            <*  string " from "
            <*> letter1)

parseBetween
  :: Monad m
   => ParserT String ParseError m (String, Location)
parseBetween = (,)
  <$> letter1
  <*  string " is between "
  <*> (Between <$> letter1
               <* string " and "
               <*> letter1)

parseAt
  :: Monad m
  => ParserT String ParseError m (String, Location)
parseAt = (,)
  <$> letter1
  <*  spaces1
  <*  string "is at "
  <*> (At <$> parseV2)

parseV2
  :: Monad m
  => ParserT String ParseError m (V2 Int)
parseV2 = V2
  <$ optional (char '+')
  <*> int
  <*  char ','
  <* optional (char '+')
  <*> int

resolve :: Graph -> String -> Maybe (V2 Int)
resolve g name = M.lookup name g >>= resolveLocation
  where
    resolveLocation :: Location -> Maybe (V2 Int)
    resolveLocation (At p)          = Just p
    resolveLocation (From offset y) = (+ offset)
      <$> resolve g y
    resolveLocation (Between x z)   = do
      x' <- resolve g x
      z' <- resolve g z
      pure $ fmap (`div` 2) (x' + z')

solve :: IO ()
solve = do
  graph <- parseGraph
  print $ resolve graph "SHOVEL"
