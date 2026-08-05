----------------------------------------------------
--              Advent of Code 2024               --
--              Day 3: Mull It Over               --
--            Solution by Lorin Lange             --
----------------------------------------------------

{-# LANGUAGE QuasiQuotes #-}

module Main where

import Text.Regex.TDFA
import Text.RawString.QQ

data Instruction = Mul Int Int | Do | Dont 
    deriving Show

regex :: String
regex = [r|mul\(([0-9]{1,3}),([0-9]{1,3})\)|do\(\)|don't\(\)|]

parse :: String -> [Instruction]
parse inp = map parseH (inp =~ regex) where
    parseH ["do()", _, _]    = Do
    parseH ["don't()", _, _] = Dont
    parseH [_, x, y]         = Mul (read x) (read y)
    parseH _                 = error "invalid instruction"

solve :: Bool -> [Instruction] -> Int
solve respectState = go True where
    go _ [] = 0
    go enabled (Do:xs) | respectState = go True xs
                       | otherwise    = go enabled xs
    go enabled (Dont:xs) | respectState = go False xs
                         | otherwise    = go enabled xs
    go True  (Mul x y:xs) = x * y + go True xs
    go False (Mul _ _:xs) = go False xs

main :: IO()
main = do input <- readFile "input.txt"
          putStrLn $ "Part 1: " ++ show (solve False $ parse input)
          putStrLn $ "Part 2: " ++ show (solve True  $ parse input)
