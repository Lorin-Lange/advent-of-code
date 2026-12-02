----------------------------------------------------
--              Advent of Code 2026               --
--          Day 2: Fulminating Farmland           --
--            Solution by Lorin Lange             --
----------------------------------------------------

module Main (main) where

import Data.List (find, unfoldr)
import qualified Data.Map.Strict as Map

colours :: String
colours = "roygbv"

distance :: String -> Int
distance prog = sum $ zipWith step ('r' : prog) prog
    where step a b = (index b - index a - 1) `mod` 6 + 1
          index c  = length $ takeWhile (/= c) colours

rearrange :: String -> String
rearrange prog   = unfoldr step ('r', counts)
    where counts          = Map.fromListWith (+) [(c, 1) | c <- prog]
          step (pos, cs)  = do c <- find (`Map.member` cs) (preferences pos)
                               pure (c, (c, Map.update decrement c cs))
          preferences pos = take 6 . dropWhile (/= pos) $ cycle (reverse colours)
          decrement n     = if n > 1 then Just (n - 1) else Nothing

main :: IO ()
main = do inp <- filter (`elem` colours) <$> readFile "input.txt"
          putStrLn $ "Part 1: " ++ show (distance inp)
          putStrLn $ "Part 2: " ++ show (distance $ rearrange inp)
