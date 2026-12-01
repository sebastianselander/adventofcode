{-# LANGUAGE TemplateHaskell #-}

module Main where

import Advent.Format (format, format', intro)
import Advent.Prelude

intro

main :: IO ()
main = do
    s <- [format|2026 1 (%u%n)*|]
    undefined
