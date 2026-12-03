module Solver where

{----------------------------------------------------------------------------------------------------------------------
    Solutions
----------------------------------------------------------------------------------------------------------------------}

part1 :: String -> Int
part1 input = let
        width = length $ lines input
        trees = parse input
    in sum . map (\t -> length $ filter (\w -> isSquare trees t w) [1..width]) $ trees

part2 :: String -> Int
part2 _input = 0

{----------------------------------------------------------------------------------------------------------------------
    Helpers
----------------------------------------------------------------------------------------------------------------------}

parse :: String -> [(Int, Int)]
parse s =
  [ (x, y)
  | (r, y) <- zip (lines s) [0 ..],
    (c', x) <- zip r [0 ..],
    '#' == c'
  ]

isSquare :: [(Int, Int)] -> (Int, Int) -> Int -> Bool
isSquare trees topLeft width = all (`elem` trees) (cornersFrom topLeft width)

-- >>> cornersFrom (2, 3) 2
-- [(2,3),(4,3),(2,5),(4,5)]
cornersFrom :: (Int, Int) -> Int -> [(Int, Int)]
cornersFrom (x, y) w =
  [ (x, y),
    (x + w, y),
    (x, y + w),
    (x + w, y + w)
  ]
