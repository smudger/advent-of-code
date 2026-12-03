module Solver where

import Data.List (group, sort, sortBy, sortOn)
import Data.Ord (comparing, Down (..))

{----------------------------------------------------------------------------------------------------------------------
    Solutions
----------------------------------------------------------------------------------------------------------------------}

part1 :: String -> Int
part1 = product
    .   map (read @Int . head)
    .   take 3
    .   sortOn (Down . length)
    .   group
    .   sort
    .   lines

part2 :: String -> Int
part2 = product
    .   map (read @Int . head)
    .   take 3
    .   sortOn length
    .   group
    .   sort
    .   lines

{----------------------------------------------------------------------------------------------------------------------
    Helpers
----------------------------------------------------------------------------------------------------------------------}
