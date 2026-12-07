{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module Main where

import Advent.Format
import Data.List.Extra (nubOrd)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromJust)
import Data.SBV
import GHC.Stack (HasCallStack)

type Instruction =
    Either
        ( Either
            (String, Integer, Integer)
            (String, Integer, Integer, String)
        )
        (String, String, String)

main :: IO ()
main = do
    input <- [format|2026 7 ((%s is at %i,%i|%s is %i,%i from %s|%s is between %s and %s)%n)*|]
    res <- Main.solve input
    let shovel_x = fromJust $ getModelValue @SatResult @AlgReal "SHOVEL_x" res
    let shovel_y = fromJust $ getModelValue @SatResult @AlgReal "SHOVEL_y" res
    let x_x = fromJust $ getModelValue @SatResult @AlgReal "X_x" res
    let x_y = fromJust $ getModelValue @SatResult @AlgReal "X_y" res
    print (shovel_x, shovel_y)
    print (x_x, x_y)

vars :: [Instruction] -> [String]
vars [] = []
vars (x : xs) = case x of
    Left (Left (s, _, _)) -> s : vars xs
    Left (Right (p, _, _, q)) -> p : q : vars xs
    Right (a, b, c) -> a : b : c : vars xs

makeMap :: [String] -> Symbolic (Map String (SReal, SReal))
makeMap [] = pure mempty
makeMap (s : xs) = do
    x <- free (s <> "_x")
    y <- free (s <> "_y")
    Map.insert s (x, y) <$> makeMap xs

solve :: (HasCallStack) => [Instruction] -> IO SatResult
solve input = sat $ do
    m <- makeMap (nubOrd $ vars input)
    go m input
  where
    go _ [] = pure ()
    go varMap (x : xs) = do
        case x of
            Left (Left (s, n, m)) -> do
                let (x, y) = varMap Map.! s
                constrain $ x .== literal (fromIntegral n)
                constrain $ y .== literal (fromIntegral m)
                go varMap xs
            Left (Right (p, n, m, q)) -> do
                let (px, py) = varMap Map.! p
                let (qx, qy) = varMap Map.! q
                constrain $ qx + literal (fromIntegral n) .== px
                constrain $ qy + literal (fromIntegral m) .== py
                go varMap xs
            Right (a, b, c) -> do
                let (ax, ay) = varMap Map.! a
                let (bx, by) = varMap Map.! b
                let (cx, cy) = varMap Map.! c
                constrain $ 2 * ax .== (bx + cx)
                constrain $ 2 * ay .== (by + cy)
                go varMap xs
