module Main where

import Data.List (sort)

convert :: Char -> Int
convert 'o' = 1
convert 'y' = 2
convert 'g' = 3
convert 'b' = 4
convert 'v' = 5
convert 'r' = 6
convert _ = error "Not a waypoint"

distance :: Int -> Int -> Int
distance to from =
    if to > from
        then to - from
        else (to - from) + 6

part1 :: String -> Int
part1 =
    fst
        . foldl' (\(acc, from) to -> (acc + distance to from, to)) (0, 6)
        . map convert
        . takeWhile (/= '\n')

part2 :: String -> Int
part2 =
    fst
        . foldl' (\(acc, from) to -> (acc + distance to from, to)) (0, 6)
        . reverse
        . sort
        . map convert
        . takeWhile (/= '\n')

main :: IO ()
main = do
    input <- readFile "inputs/day2.txt"
    print (part1 input)
    print (part2 input)
