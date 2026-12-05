module Main where

import Advent.Format
import Advent.Prelude
import Control.Monad.State (MonadState (..), State, evalState, modify)
import Data.List.Extra (nubOrd, replace)
import Data.Map.Strict (Map, (!))
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

main :: IO ()
main = do
    input <- parse <$> [format|2026 5 ((\[(bksp!|oct!|/%d|\*%d|%d->%d|%d)\])& )%n|]
    print input
    print $ sum $ nubOrd $ solve 3 [0] input
    print $ sum $ nubOrd $ concat $ evalState (simulate input [0]) (emptyCache input)

data Instruction = Oct | Div Int | Mul Int | Int :->: Int | Dig Int
    deriving (Show, Eq, Ord)

parse :: [Either (Either (Either (Either (Either String String) Int) Int) (Int, Int)) Int] -> [Instruction]
parse = map convert
  where
    convert x = case x of
        Left (Left (Left (Right n))) -> Div n
        Left (Left (Right n)) -> Mul n
        Left (Left (Left (Left s)))
            | Left "bksp" <- s -> Div 10
            | otherwise -> Oct
        Right n -> Dig n
        Left (Right (n, m)) -> n :->: m

interpret :: Instruction -> Int -> Int
interpret Oct n = fromDigits 10 $ toDigits 8 n
interpret (Div m) n = n `div` m
interpret (Mul m) n = n * m
interpret (Dig m) n = n * 10 + m
interpret (p :->: q) n
    | p == 0 && n == 0 = q
    | otherwise = fromDigits 10 $ replace [p] [q] (toDigits 10 n)

solve :: Int -> [Int] -> [Instruction] -> [Int]
solve n ms ins = concat $ timesScan n f ms
  where
    f = concatMap (\g -> fmap (`interpret` g) ins)

type Cache = Map Instruction (Set Int)

emptyCache :: [Instruction] -> Cache
emptyCache ins = Map.fromList (map (,Set.empty) ins)

simulate :: [Instruction] -> [Int] -> State Cache [[Int]]
simulate instructions = go
  where
    go [] = pure []
    go input = do
        cache <- get
        let xs = [((ins, n), interpret2 ins n) | ins <- instructions, n <- input, Set.notMember n (cache ! ins)]
        xs <- nubOrd <$> mapM (\((ins, done), n) -> modify (Map.insertWith Set.union ins (Set.singleton done)) >> pure n) xs
        (xs :) <$> go xs
    interpret2 ins n = if res > 9999 then n else res
      where
        res = interpret ins n
