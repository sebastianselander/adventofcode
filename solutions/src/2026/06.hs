{-# LANGUAGE ViewPatterns #-}

module Main where

import Advent.Format
import Advent.Prelude
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, freeze, readArray, thaw, writeArray)
import Data.Array.Unboxed (UArray, assocs, bounds, listArray)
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
    let middle =
            fst
                . fst
                . head
                . sortOn snd
                . fmap (maximumOn snd)
                . groupOn (fst . fst)
                $ filter ((< 1_000_000) . snd)
                $ assocs
                $ fw g
    print middle

fw :: UArray (Int, Int) Int -> UArray (Int, Int) Int
fw dist0 = runST $ do
    let ((lo, _), (hi, _)) = bounds dist0
    arr <- thaw dist0 :: ST s (STUArray s (Int, Int) Int)
    forM_ [lo .. hi] $ \k -> do
        forM_ [lo .. hi] $ \i -> do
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
