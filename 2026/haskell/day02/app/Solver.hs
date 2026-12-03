module Solver where
import Data.List (sortBy)
import Data.Ord (comparing, Down (..))

{----------------------------------------------------------------------------------------------------------------------
    Solutions
----------------------------------------------------------------------------------------------------------------------}

part1 :: String -> Int
part1 = runFrom R . map parse

part2 :: String -> Int
part2 = runFrom R . sortBy (comparing Down) . map parse

{----------------------------------------------------------------------------------------------------------------------
    Helpers
----------------------------------------------------------------------------------------------------------------------}

runFrom :: Pos -> [Pos] -> Int
runFrom start = fst . foldl' (\(d, p) m -> (d + dist p m, m)) (0, start) 

data Pos = O | Y | G | B | V | R
    deriving (Show, Eq, Ord)

parse :: Char -> Pos
parse 'o' = O
parse 'y' = Y
parse 'g' = G
parse 'b' = B
parse 'v' = V
parse 'r' = R
parse _ = undefined

index :: Pos -> Int
index O = 1
index Y = 2
index G = 3
index B = 4
index V = 5
index R = 6
 
-- >>> dist R R
-- 6
-- >>> dist O Y
-- 1
-- >>> dist B G
-- 5
dist :: Pos -> Pos -> Int
dist x y
    | x < y = (index y - index x)
    | otherwise = 6 + (index y - index x)
