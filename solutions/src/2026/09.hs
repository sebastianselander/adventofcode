{-# LANGUAGE MultiWayIf #-}

module Main where

import Advent.Coord
import Advent.Format
import Data.Array (assocs)
import Data.List (intersect)
import Data.Map (Map)
import Data.Map qualified as Map

main :: IO ()
main = do
    input <- getArrayInput 2026 09
    let res = solve1 (Map.fromList $ assocs input)
    print $ microseconds res

microseconds :: Map Coord Char -> Int
microseconds input = sum [cost e * (1 + row + col * 1000) | (C row col, e) <- Map.toList input]
  where
    cost '|' = 2
    cost '-' = 3
    cost 'F' = 5
    cost '7' = 7
    cost 'L' = 11
    cost 'J' = 13
    cost _ = 0

solve1 :: Map Coord String -> Map Coord String
solve1 arr = case deduce arr of
    (arr', 0) -> arr'
    (arr', _) -> solve1 arr'

deduce :: Map Coord String -> (Map Coord String, Int)
deduce arr = foldl' step (arr, 0) (Map.keys arr)
  where
    step :: (Map Coord String, Int) -> Coord -> (Map Coord String, Int)
    step (arr', cnt) ix =
        case deduceOne arr' ix of
            [c] | arr' Map.! ix /= c -> (Map.insert ix c arr', cnt + 1)
            _ -> (arr', cnt)

constraints :: Map Coord Char -> Map Coord String
constraints arr =
    Map.fromList $
        filter (\(_, e) -> any (`elem` "|-JFL7") e) $
            fmap (\ix -> (ix, deduceOne arr ix)) (Map.keys arr)

deduceOne :: Map Coord String -> Coord -> [Char]
deduceOne array coord | array Map.! coord /= "." = []
deduceOne array coord =
    filter
        (/= array Map.! coord)
        $ foldr
            intersect
            "-|7JFL"
            [ possible (up - coord, Map.lookup up array)
            , possible (down - coord, Map.lookup down array)
            , possible (leftOf - coord, Map.lookup leftOf array)
            , possible (rightOf - coord, Map.lookup rightOf array)
            ]
  where
    up = above coord
    down = below coord
    leftOf = left coord
    rightOf = right coord

possible :: (Coord, Maybe String) -> String
possible (dir, Nothing) =
    if
        | dir == north -> "7F-"
        | dir == east -> "|7J"
        | dir == west -> "|LF"
        | dir == south -> "-JL"
        | otherwise -> "-|J7FL"
possible (dir, Just "#") =
    if
        | dir == north -> "7F-"
        | dir == east -> "|7J"
        | dir == west -> "|LF"
        | dir == south -> "-JL"
        | otherwise -> "-|J7FL"
possible (dir, Just c) =
    if
        -- String `elem` String
        | dir == north, c `elem` "-LJ" -> "-F7"
        | dir == north, c `elem` "|F7" -> "|JL"
        | dir == south, c `elem` "|LJ" -> "|F7"
        | dir == south, c `elem` "-F7" -> "-JL"
        | dir == west, c `elem` "|J7" -> "|FL"
        | dir == west, c `elem` "-LF" -> "-J7"
        | dir == east, c `elem` "-J7" -> "-LF"
        | dir == east, c `elem` "|LF" -> "|J7"
        | otherwise -> "-|J7FL"
