module Main where

import Advent.Format
import Advent.Prelude
import Data.List (sortBy, sortOn)
import Data.List.Extra (splitOn)
import Data.Map (Map)
import Data.Map qualified as Map

pattern_ :: String
pattern_ = "roygbv"

main :: IO ()
main = do
    input <- [format|2026 2 %c*%n|]
    print $ solve input
    print $ solve $ sortOn farthest input

solve :: [Char] -> Int
solve = snd . foldl' (\(curr, total) next -> (next, total + get curr next)) ('r', 0)

farthest :: Char -> Int
farthest 'r' = 1
farthest 'v' = 2
farthest 'b' = 3
farthest 'g' = 4
farthest 'y' = 5
farthest _ = 6

get :: Char -> Char -> Int
get from to =
    let Just xs = Map.lookup from distances
     in snd $ head $ filter ((== to) . fst) xs

distances :: Map Char [(Char, Int)]
distances = Map.fromList [(c, zip (b <> a <> [c]) [1 ..]) | c <- pattern_, let [a, b] = splitOn [c] pattern_]
