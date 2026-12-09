module Day8.Day8 where
import           Debug.Trace               (trace)
import           Parser
import           ParserJourney.ParserError (ParseError (ParseError))

data PasswordInfo
  = PWInfo {
      seed           :: String,
      passwordStart  :: Int,
      passwordLength :: Int
  }

parsePasswordInfo :: IO PasswordInfo
parsePasswordInfo = fst
  <$> parseFile parsePasswordInfo' "app/Day8/input.txt"
  where
    parsePasswordInfo' :: ParserT String ParseError IO PasswordInfo
    parsePasswordInfo' = PWInfo
      <$> (string "Seed: " *> some letter <* newline)
      <*> (string "Password start: " *> int <* newline)
      <*> (string "Password length: " *> int <* newline)


algorithm :: PasswordInfo -> String
algorithm (PWInfo s ps pl) = go (0, 1) s
  where
    go (n, n') acc
      | length acc > ps + pl =
            take pl (drop (ps - 1) acc)
      | otherwise =
          go (n+1, n'+1) (acc ++ reverse (take n' (drop n acc)))

calculateLength :: Integer -> Integer -> Integer
calculateLength seedLen n =
  seedLen + (n * (n + 1)) `div` 2

lowestpForSeedLen :: Integer -> Integer -> Integer
lowestpForSeedLen p seedLen
  = binSearch (\n -> calculateLength seedLen n > p) 0 (p + 1)

binSearch :: (Integer -> Bool) -> Integer -> Integer -> Integer
binSearch p low high
  | high - low <= 1 = high
  | p mid           = binSearch p low mid
  | otherwise       = binSearch p mid high
  where
   mid = (high + low) `div` 2

previousPosition :: Integer -> Integer -> Integer -> Integer
previousPosition seedLen n p =
  let oldLength = calculateLength seedLen (n-1)
      offset    = p - oldLength
      sourcePos = 2 * n - 2 - offset
   in sourcePos

charAt :: String -> Integer -> Char
charAt seed' p
  | p < seedLength = seed' !! fromInteger p
  | otherwise      = charAt seed' prev
 where
   seedLength = toInteger $ length seed'
   n          = lowestpForSeedLen p seedLength
   prev       = previousPosition seedLength n p

algorithm2 :: PasswordInfo -> String
algorithm2 (PWInfo s ps pl) =
  map (charAt s) [start..start+len - 1]
 where
   start = toInteger ps - 1
   len   = toInteger pl

solve :: IO ()
solve =  do
  pw <- parsePasswordInfo
  print $ algorithm pw
  print $ algorithm2 (pw { passwordStart = passwordStart pw + 100000000000000 })
