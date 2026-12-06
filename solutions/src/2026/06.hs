{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module Main where

import Advent.Coord
import Advent.Format
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, freeze, readArray, thaw, writeArray)
import Data.Array.Unboxed (UArray, assocs, bounds, listArray, (!))
import Data.IntMap qualified as Map
import Data.IntMap.Strict (IntMap)
import Data.List (sortOn)
import Data.List.Extra (groupOn, maximumOn)
import Data.Set qualified as Set

main :: IO ()
main = do
    input <- [format|2026 6 (%u-(%u&,)%n)*|]
    let upper = maximum $ concat [a : as | (a, as) <- input]
    let xs = Set.fromList $ concat [map (from,) tos <> map (,from) tos | (from, tos) <- input]
    let g =
            listArray
                ((0, 0), (upper, upper))
                [ cost
                | x <- [0 .. upper]
                , y <- [0 .. upper]
                , let cost = if (x, y) `Set.member` xs then 1 else maxBound
                ]
    let costs = fw g
    let middle =
            fst
                . fst
                . head
                . sortOn snd
                . fmap (maximumOn snd)
                . groupOn (fst . fst)
                $ filter ((< 1_000_000) . snd)
                $ assocs costs
    print middle
    let C y x = sim costs $ Map.fromList [(1, C 30 47), (2, C 59 29), (3, C 35 56)]
    print (x, y)

fw :: UArray (Int, Int) Int -> UArray (Int, Int) Int
fw dist0 = runST $ do
    let ((lo, _), (hi, _)) = bounds dist0
    arr <- thaw dist0 :: ST s (STUArray s (Int, Int) Int)
    forM_ [lo .. hi] $ \k -> forM_ [lo .. hi] $ \i -> do
        dik <- readArray arr (i, k)
        if dik > 1_000_000
            then pure ()
            else forM_ [lo .. hi] $ \j -> do
                dkj <- readArray arr (k, j)
                if dkj > 1_000_000
                    then pure ()
                    else do
                        dij <- readArray arr (i, j)
                        let kCost = dik + dkj
                        when (kCost < dij) $ writeArray arr (i, j) kCost
    freeze arr

triangulate :: UArray (Int, Int) Int -> IntMap Coord -> Int -> Maybe Coord
triangulate costs knowns next =
    let possibilities =
            foldr1
                Set.intersection
                [ ps
                | (node, c) <- Map.toList knowns
                , let d = costs ! (node, next)
                , let ps =
                        Set.fromList
                            [ c'
                            | x <- [c.x - d - 1 .. c.x + d + 1]
                            , y <- [c.y - d - 1 .. c.y + d + 1]
                            , let c' = C y x
                            , manhattan c c' == d
                            ]
                ]
     in if Set.size possibilities == 1 then Just (head (Set.toList possibilities)) else Nothing

sim :: UArray (Int, Int) Int -> IntMap Coord -> Coord
sim costs known = case Map.lookup 2026 known of
    Nothing ->
        sim
            costs
            ( foldr (uncurry Map.insert) known $
                [(n, c) | n <- [1 .. 2026], not $ Map.member n known, Just c <- pure (triangulate costs known n)]
            )
    Just c -> c
