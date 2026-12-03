module Solver where
import Debug.Trace (traceShowId)

{----------------------------------------------------------------------------------------------------------------------
    Solutions
----------------------------------------------------------------------------------------------------------------------}

part1 :: String -> Int
part1 input = let
        width = length $ lines input
        trees = parse input
    in sum . map (\t -> length $ filter (\w -> isSquare trees t w) [1..width]) $ trees

part2 :: String -> Int
part2 input = let
        width = length $ lines input
        trees = parse input
    in (`div` 4) . sum . map (\t1 -> length $ filter (\t2 -> (t1 /= t2) && (isSquare2 trees t1 t2)) trees) $ trees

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

isSquare2 :: [(Int, Int)] -> (Int, Int) -> (Int, Int) -> Bool
isSquare2 trees topLeft topRight = all (`elem` trees) (cornersFrom2 topLeft topRight)

-- >>> cornersFrom (2, 3) 2
-- [(2,3),(4,3),(2,5),(4,5)]
cornersFrom :: (Int, Int) -> Int -> [(Int, Int)]
cornersFrom (x, y) w =
  [ (x, y),
    (x + w, y),
    (x, y + w),
    (x + w, y + w)
  ]

-- >>> cornersFrom2 (0, 0) (2, 1)
-- [(0,0),(2,1),(1,3),(-1,2)]
-- >>> cornersFrom2 (4, 0) (6, 4)
-- [(4,0),(6,4),(2,6),(0,2)]
cornersFrom2 :: (Int, Int) -> (Int, Int) -> [(Int, Int)]
cornersFrom2 (x1, y1) (x2, y2) =
  [ (x1, y1),
    (x2, y2),
    (x2 + y1 - y2, y2 + x2 - x1),
    (x1 + y1 - y2, y1 + x2 - x1)
  ]
