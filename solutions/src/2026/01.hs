{-# LANGUAGE TemplateHaskell #-}

module Main where

import Advent.Format (format, intro)
import Data.List (group, sort, sortOn)

intro

main :: IO ()
main = do
    s <- [format|2026 1 (%u%n)*|]
    let xs = sortOn length $ group $ sort s
    print $ product $ map head $ take 3 $ reverse xs
    print $ product $ map head $ take 3 xs
