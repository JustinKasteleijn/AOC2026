{-# LANGUAGE InstanceSigs        #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Day4.Day4 where

import           Control.Applicative       hiding (many, some)
import           Data.Bifunctor            (Bifunctor (second))
import           Data.List
import           Data.List.Split
import           Data.Monoid               (Sum (Sum))
import           Parser
import           ParserJourney.ParserError (ParseError)
import           ParserJourney.ParserInput (Position (col))
import           Part                      (Part (..))

type Barcode = [Color]

data Color
  = Red
  | Orange
  | Yellow
  | Green
  | Blue
  | Violet
  | AnyColor
  | Conflict
  deriving (Show, Eq)

instance Semigroup Color where
  (<>) :: Color -> Color -> Color
  AnyColor <> c = c
  c <> AnyColor = c
  Conflict <> _ = Conflict
  _ <> Conflict = Conflict
  a <> b
    | a == b    = a
    | otherwise = Conflict

instance Monoid Color where
  mempty :: Color
  mempty = AnyColor

pColor :: Monad m => ParserT String ParseError m Color
pColor = (AnyColor <$ char '?')
         <|> (Red <$ char 'r')
         <|> (Orange <$ char 'o')
         <|> (Yellow <$ char 'y')
         <|> (Green <$ char 'g')
         <|> (Blue <$ char 'b')
         <|> (Violet <$ char 'v')

pColorWithSize
  :: Monad m
  => ParserT String ParseError m (Barcode, Int)
pColorWithSize = (,)
  <$> some pColor
  <*> (pred . col <$> getPosition)

parseBarcodes :: FilePath -> IO [(Barcode, Int)]
parseBarcodes file = fst
  <$> parseFile
        (lines1 pColorWithSize)
        file

checkBarcode :: Barcode -> Int -> [Int]
checkBarcode barcode size = take 1 [ i
  | i <- [1 .. size]
  , isValidInstruction i barcode
  ]

isValidInstruction :: Int -> Barcode -> Bool
isValidInstruction n = all
  ((/= Conflict) . mconcat)
  . transpose
  . chunksOf n

solve :: Part -> IO ()
solve part = do
  content <- parseBarcodes "app/Day4/input.txt"
  case part of
    Part1 -> print $ sum $ concatMap (uncurry checkBarcode) content
    Part2 -> let (barcode, Sum size) = foldMap (second Sum) content
              in print $ sum $ checkBarcode barcode size
