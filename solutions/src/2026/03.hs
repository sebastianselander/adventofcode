{-# LANGUAGE OverloadedRecordDot #-}

module Main where

import Advent.Coord (Coord (..), below, right)
import Advent.Format
import Advent.Prelude
import Data.Array

main :: IO ()
main = do
    array <- getArrayInput' @Array 2026 3
    print $ length $ concatMap (square array) (indices array)

square :: Array Coord Char -> Coord -> [(Coord, Coord, Coord, Coord)]
square forest pos =
    [ ( pos
      , r
      , b
      , d
      )
    | n <- [1 .. bottomright.x]
    , let r = times n right pos
    , let b = times n below pos
    , let d = times n (right . below) pos
    , inRange bounds' r
    , inRange bounds' b
    , inRange bounds' d
    , inRange bounds' pos
    , forest ! pos == '#'
    , forest ! r == '#'
    , forest ! b == '#'
    , forest ! d == '#'
    ]
  where
    bounds'@(_, bottomright) = bounds forest
