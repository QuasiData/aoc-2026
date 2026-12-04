module Main where

import Control.Monad.ST (ST, runST)
import Data.Char (ord)
import Data.IntSet qualified as IS
import Data.Vector.Mutable qualified as MV
import Data.Vector.Unboxed qualified as U

data Barcode = Barcode
    { lowerBound :: !Int
    , labels :: !(U.Vector (Int, Char))
    }
    deriving (Show, Eq)

mkBarcode :: String -> Barcode
mkBarcode input = Barcode bound known
  where
    known =
        U.fromList
            [ (i, c)
            | (i, c) <- zip [0 ..] input
            , c /= '?'
            ]

    distinct = U.foldl' (\acc (_, c) -> IS.insert (ord c) acc) IS.empty known

    bound = max 1 (IS.size distinct)

validPeriod :: U.Vector (Int, Char) -> Int -> Bool
validPeriod known period = runST $ do
    slots <- MV.replicate period Nothing
    check slots 0
  where
    check :: MV.MVector s (Maybe Char) -> Int -> ST s Bool
    check slots !j
        | j == U.length known = pure True
        | otherwise = do
            let (i, c) = known U.! j
                slot = i `mod` period

            prev <- MV.read slots slot
            case prev of
                Nothing -> do
                    MV.write slots slot (Just c)
                    check slots (j + 1)
                Just c'
                    | c' == c -> check slots (j + 1)
                    | otherwise -> pure False

minPeriod :: Barcode -> Int
minPeriod (Barcode bound known) = go bound
  where
    go !period
        | validPeriod known period = period
        | otherwise = go (period + 1)

part1 :: String -> Int
part1 = sum . map (minPeriod . mkBarcode) . lines

part2 :: String -> Int
part2 = minPeriod . mkBarcode . concat . lines

main :: IO ()
main = do
    input <- readFile "inputs/day4.txt"
    print (part1 input)
    print (part2 input)
