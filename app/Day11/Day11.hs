module Day11.Day11 where

import           Control.Applicative       hiding (many, optional, some)
import           Data.List                 (foldl', sort)
import           Parser
import           ParserJourney.ParserError

data Condition
  = LessThan Int
  | GreaterThan Int
  deriving (Show, Eq)

data Expr
  = Add Int
  | Sub Int
  | If Condition Expr
  deriving (Show, Eq)

eval :: Expr -> Int -> Int
eval (Add n) acc = acc + n
eval (Sub n) acc = n - acc
eval (If condition expr) acc
  | satisfies condition acc = eval expr acc
  | otherwise               = acc

satisfies :: Condition -> Int -> Bool
satisfies (LessThan n)    x = x < n
satisfies (GreaterThan n) x = x > n

parseIff
  :: Monad m
  => ParserT String ParseError m (Expr -> Expr)
parseIff = do
  _ <- spaces0
  _ <- string "if acc "
  ord <- LessThan <$ char '<'
     <|> GreaterThan <$ char '>'
  _ <- spaces0
  n <- int
  pure $ If (ord n)

parseAdd
  :: Monad m
  => ParserT String ParseError m Expr
parseAdd = Add
  <$  string "acc + "
  <*> int

parseSub
  :: Monad m
  => ParserT String ParseError m Expr
parseSub = Sub
  <$> int
  <*  string " - acc"

parseExpr
  :: Monad m
  => ParserT String ParseError m Expr
parseExpr = do
  _     <- string "acc = "
  expr' <- parseAdd <|> parseSub
  condition <- optional parseIff
  pure $ maybe expr' ($ expr') condition

parseExprs :: FilePath -> IO [Expr]
parseExprs file = fst <$>
  parseFile (lines1 parseExpr) file

evalProgram :: [Expr] -> Int
evalProgram = foldl' (flip eval) 2026

data Interval = Interval Int Int
  deriving (Show, Eq, Ord)

conditionTrue :: Condition -> Interval -> [Interval]
conditionTrue (LessThan n) (Interval lo hi)
  | lo >= n  = []
  | otherwise = [Interval lo (min hi (n - 1))]
conditionTrue (GreaterThan n) (Interval lo hi)
  | hi <= n  = []
  | otherwise = [Interval (max lo (n + 1)) hi]

conditionFalse :: Condition -> Interval -> [Interval]
conditionFalse (LessThan n) (Interval lo hi)
  | hi < n   = []
  | otherwise = [Interval (max lo n) hi]
conditionFalse (GreaterThan n) (Interval lo hi)
  | lo > n   = []
  | otherwise = [Interval lo (min hi n)]

predecessors :: Expr -> Interval -> [Interval]
predecessors (Add n) (Interval lo hi) =
  [Interval (lo - n) (hi - n)]
predecessors (Sub n) (Interval lo hi) =
  [Interval (n - hi) (n - lo)]
predecessors (If condition expr) interval =
  let unchanged =
        conditionFalse condition interval
      changed =
        concatMap
          (conditionTrue condition)
          (predecessors expr interval)
  in unchanged ++ changed

mergeIntervals :: [Interval] -> [Interval]
mergeIntervals = reverse . foldl' merge [] . sort
  where
    merge [] interval = [interval]

    merge (Interval lo' hi' : rest) (Interval lo hi)
      | lo <= hi' + 1 =
          Interval lo' (max hi hi') : rest

      | otherwise =
          Interval lo hi : Interval lo' hi' : rest

runBackwards :: [Expr] -> [Interval]
runBackwards =
  foldl' step [Interval 2026 2026] . reverse
  where
    step intervals expr =
      mergeIntervals
        (concatMap (predecessors expr) intervals)

solve :: IO ()
solve = do
  content <- parseExprs "app/Day11/input.txt"

  let intervals = runBackwards content
      count = sum
        [ hi - lo + 1
        | Interval lo hi <- intervals
        ]

  print $ evalProgram content
  print count
