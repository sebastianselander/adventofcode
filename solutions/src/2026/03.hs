{-# LANGUAGE OverloadedRecordDot #-}

module Main where

import Advent.Coord (Coord (..), below, right, turnRight)
import Advent.Format
import Advent.Prelude
import Data.Array
import Data.List.Extra (nubOrd)
import Data.Set (Set)
import Data.Set qualified as Set

main :: IO ()
main = do
    forest <- getArrayInput @Array 2026 3
    let trees = [ix | (ix, e) <- assocs forest, e == '#']
    print $ length $ concatMap (part1 forest) (indices forest)
    print $
        length $
            nubOrd $
                filter (not . Set.null) $
                    fmap
                        (uncurry $ part2 forest)
                        [(t1, t2) | t1 <- trees, t2 <- trees, t1 /= t2]

part1 :: Array Coord Char -> Coord -> [(Coord, Coord, Coord, Coord)]
part1 forest pos =
    [ ( pos
      , r
      , b
      , rb
      )
    | m <- [1 .. bottomright.y]
    , let r = times m right pos
    , let b = times m below pos
    , let rb = times m (right . below) pos
    , inRange bounds' r
    , inRange bounds' b
    , inRange bounds' rb
    , inRange bounds' pos
    , forest ! pos == '#'
    , forest ! r == '#'
    , forest ! b == '#'
    , forest ! rb == '#'
    ]
  where
    bounds'@(_, bottomright) = bounds forest

part2 :: Array Coord Char -> Coord -> Coord -> Set Coord
part2 forest tree1 tree2 =
    let delta = turnRight $ tree1 - tree2
        l = [tree1, tree2, tree1 - delta, tree2 - delta]
     in if all (\pos -> inRange (bounds forest) pos && forest ! pos == '#') l then Set.fromList l else mempty
