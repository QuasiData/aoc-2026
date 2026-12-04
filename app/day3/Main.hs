module Main where

import Control.Monad (guard)
import Data.Vector (Vector)
import Data.Vector qualified as V

data Tree = Tree
    { row :: Int
    , col :: Int
    }
    deriving (Show, Eq, Ord)

data Block = BTree Tree | Ground
    deriving (Show, Eq)

tree :: Block -> Maybe Tree
tree (BTree t) = Just t
tree Ground = Nothing

data Forest = Forest Int (Vector Block)
    deriving (Show, Eq)

toBlock :: Int -> (Int, Char) -> Block
toBlock size (index, '#') = BTree $ Tree (index `div` size) (index `mod` size)
toBlock _ _ = Ground

toForest :: [String] -> Forest
toForest input = Forest size $ V.fromList $ (map (toBlock size) . zip [0 ..] . concat) input
  where
    size = length input

data Square = Square Tree Tree Tree Tree
    deriving (Show, Eq)

countSquares :: Forest -> [Square]
countSquares (Forest size blocks) = go 0 []
  where
    pairs = toPairs $ V.mapMaybe tree blocks
    pairLen = length pairs

    inbounds (r, c) =
        0 <= r
            && r < size
            && 0 <= c
            && c < size

    rcToIndex (r, c) = r * size + c

    go index sqs
        | index == pairLen = sqs
        | otherwise =
            let (t1@(Tree r1 c1), t2@(Tree r2 c2)) = pairs V.! index
                dr = (r2 - r1)
                dc = (c2 - c1)

                rc3 = (r1 - dc, c1 + dr)
                rc4 = (r2 - dc, c2 + dr)

                next = go (index + 1)
             in if inbounds rc3 && inbounds rc4
                    then case (tree (blocks V.! rcToIndex rc3), tree (blocks V.! rcToIndex rc4)) of
                        (Just t3, Just t4) -> next (Square t1 t2 t3 t4 : sqs)
                        _ -> next sqs
                    else next sqs

toPairs :: Vector Tree -> Vector (Tree, Tree)
toPairs xs = do
    t1 <- xs
    t2 <- xs
    guard (t1 < t2)
    pure (t1, t2)

isUpright :: Square -> Bool
isUpright (Square (Tree r1 c1) (Tree r2 c2) (Tree r3 c3) (Tree r4 c4)) = (r1 == r2 || r1 == r3 || r1 == r4) && (c1 == c2 || c1 == c3 || c1 == c4)

part1 :: String -> Int
part1 = const 0

part2 :: String -> Int
part2 = const 0

main :: IO ()
main = do
    input <- readFile "inputs/day3.txt"
    print (part1 input)
    print (part2 input)
