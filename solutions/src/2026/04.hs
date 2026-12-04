{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}

module Main where

import Advent.Format
import Data.Sequence (Seq (..))
import Data.Sequence qualified as Seq

main :: IO ()
main = do
    input <- [format|2026 04 (%y%n)*|]
    print $ sum $ fmap solve input
    print $ solve $ concat input

(=!=) :: Char -> Char -> Bool
'?' =!= _ = True
_ =!= '?' = True
a =!= b = a == b

fits :: Seq.Seq Char -> [Char] -> Bool
fits _ [] = True
fits Seq.Empty _ = False
fits (x :<| xs) (y : ys)
    | x == '?' = fits (xs Seq.|> y) ys
    | y == '?' = fits (xs Seq.|> x) ys
    | x == y = fits (xs Seq.|> x) ys
    | otherwise = False

solve :: [Char] -> Int
solve xs = minimum [length ys | n <- [1 .. length xs], let ys = take n xs, fits (Seq.fromList ys) xs]
