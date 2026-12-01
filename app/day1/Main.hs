module Main (main) where

import Data.Function (on)
import Data.List
import Data.List.NonEmpty qualified as NE

sortedContainers :: String -> [Int]
sortedContainers input = map fst $ sortBy (compare `on` snd) groups
  where
    -- All ids sorted
    ids = sort $ map read (lines input)

    -- [(id, count), ...] one entry for each unique id
    groups = map (\l -> (NE.head l, NE.length l)) (NE.group ids)

part1 :: String -> Int
part1 = foldl' (*) 1 . take 3 . reverse . sortedContainers

part2 :: String -> Int
part2 = foldl' (*) 1 . take 3 . sortedContainers

main :: IO ()
main = do
    input <- readFile "inputs/day1.txt"

    print (part1 input)
    print (part2 input)
