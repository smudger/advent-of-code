module Solver where

import Data.List (nub, partition)
import Data.Map (Map)
import Data.Map qualified as M
import Data.Set (Set)
import Data.Set qualified as S

{----------------------------------------------------------------------------------------------------------------------
    Solutions
----------------------------------------------------------------------------------------------------------------------}

part1 :: Graph -> Int
part1 g = S.size $ paths g "you" "out"

part2 :: Graph -> Int
part2 g = S.size $ paths g "svr" "fft"

-- >>> parse "aaa: you hhh\nyou: bbb ccc"
-- fromList [("aaa",fromList ["hhh","you"]),("you",fromList ["bbb","ccc"])]
parse :: String -> Graph
parse = M.fromList . map parseLine . lines
  where
    parseLine :: String -> (Node, Set Node)
    parseLine l =
      let node = take 3 l
          neighbours = S.fromList . words . drop 5 $ l
       in (node, neighbours)

{----------------------------------------------------------------------------------------------------------------------
    Helpers
----------------------------------------------------------------------------------------------------------------------}

type Node = String

type Graph = Map Node (Set Node)

type Path = [Node]

paths :: Graph -> Node -> Node -> Set Path
paths g from to = pathsAux S.empty (S.singleton [from])
  where
    pathsAux :: Set Path -> Set Path -> Set Path
    pathsAux acc xs
      | S.null xs = acc
      | otherwise =
          let (x, xs') = S.deleteFindMin xs
              (finished, partial) = S.partition (isFinished to) (stepsFrom g x)
           in pathsAux (S.union acc finished) (S.union xs' partial)

isFinished :: Node -> Path -> Bool
isFinished _ [] = error "empty path"
isFinished end (n : _) = n == end

stepsFrom :: Graph -> Path -> Set Path
stepsFrom _ [] = error "empty path"
stepsFrom g p@(x : _) = case (M.!?) g x of
  Nothing -> S.empty
  Just ns -> S.filter (\p' -> length (nub p') == length p') . S.map (\n -> n : p) $ ns