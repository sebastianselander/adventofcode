{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module Main where

import Advent.Format

main :: IO ()
main = do
    (seed, start, len) <- [format|2026 8 (Seed: %s%nPassword start: %u%nPassword length: %u)%n|]
    print (seed, start, len)
    let q n = (1 + floor (sqrt (8 * (fromIntegral n - fromIntegral (length seed)) + 1))) `div` 2
    let k n = length seed + ((q n * (q n - 1)) `div` 2) + 2 * q n - 2 - n
    let idx n
            | n < length seed = n
            | otherwise = idx (k n)
    putStrLn ((seed !!) . idx <$> take len [start - 1 ..])
    putStrLn ((seed !!) . idx <$> take len [start + 100000000000000 - 1 ..])
