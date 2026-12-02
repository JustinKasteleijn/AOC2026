module AOCUtils where


windows :: [a] -> [(a,a)]
windows xs = zip xs (tail xs)
