----------------------------------------------------
--              Advent of Code 2024               --
--              Day 3: Mull It Over               --
--            Solution by Lorin Lange             --
----------------------------------------------------

{-# LANGUAGE QuasiQuotes #-}

module Main where

import Data.List (foldl')
import Text.Regex.TDFA
import Text.RawString.QQ

data Instruction = Mul Int Int | Do | Don't
    deriving Show

parse :: String -> [Instruction]
parse inp = map parseH (inp =~ regex :: [[String]]) where
    parseH ["do()",    _, _] = Do
    parseH ["don't()", _, _] = Don't
    parseH [_,         x, y] = Mul (read x) (read y)
    parseH m                 = error ("invalid instruction: " ++ show m)
    regex = [r|mul\(([0-9]{1,3}),([0-9]{1,3})\)|do\(\)|don't\(\)|]

part1 :: [Instruction] -> Int
part1 instrs = sum [x * y | Mul x y <- instrs]

part2 :: [Instruction] -> Int
part2 = snd . foldl' step (True, 0) where
    step (_,    acc) Do        = (True,  acc)
    step (_,    acc) Don't     = (False, acc)
    step (True, acc) (Mul x y) = (True, acc + x * y)
    step st          _         = st

main :: IO ()
main = do instrs <- parse <$> readFile "input.txt"
          putStrLn $ "Part 1: " ++ show (part1 instrs)
          putStrLn $ "Part 2: " ++ show (part2 instrs)
