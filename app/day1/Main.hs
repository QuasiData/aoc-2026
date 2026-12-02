module Main (main) where

import Data.List (sort)
import Data.List.NonEmpty qualified as NE

sortedContainers :: String -> [Int]
sortedContainers =
    map snd
        . sort
        . map (\l -> (NE.length l, NE.head l))
        . NE.group
        . sort
        . map read
        . lines

part1 :: String -> Int
part1 = product . take 3 . reverse . sortedContainers

part2 :: String -> Int
part2 = product . take 3 . sortedContainers

main :: IO ()
main = do
    input <- readFile "inputs/day1.txt"

    print (part1 input)
    print (part2 input)
