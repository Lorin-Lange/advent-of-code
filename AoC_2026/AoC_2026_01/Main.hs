----------------------------------------------------
--              Advent of Code 2026               --
--               Day 1: Dusty Shed                --
--            Solution by Lorin Lange             --
----------------------------------------------------

module Main (main) where

import Data.List (sort, sortBy, groupBy)

getBy :: ((Int, Int) -> (Int, Int) -> Ordering) -> [Int] -> Int
getBy o = product
        . map (\(_, x) -> x)
        . take 3
        . sortBy o
        . map (\lst -> (length lst, head lst))
        . groupBy (==)

main :: IO()
main = do inp <- sort . map read . lines <$> readFile "input.txt"
          putStrLn $ "Part 1: " ++ show (getBy (\(a, _) (b, _) -> compare b a) inp)
          putStrLn $ "Part 2: " ++ show (getBy (\(a, _) (b, _) -> compare a b) inp)
