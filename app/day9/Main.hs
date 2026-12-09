{-# LANGUAGE OverloadedLists #-}

module Main where

import Control.Monad (guard)
import Data.Bifunctor (first)
import Data.Char (isAlpha)
import Data.Maybe (catMaybes)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Void (Void)
import System.Exit (die)
import Text.Megaparsec
import Text.Megaparsec.Char (hspace1)
import Text.Megaparsec.Char.Lexer qualified as L

type Parser = Parsec Void String

sc :: Parser ()
sc = L.space hspace1 empty empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

char :: Char -> Parser Char
char = lexeme . single

symbol :: String -> Parser String
symbol = L.symbol sc

decimal :: Parser Int
decimal = lexeme (L.signed (pure ()) L.decimal)

parseIdent :: Parser String
parseIdent = lexeme (some (satisfy isAlpha))

isCircuit :: Char -> Bool
isCircuit '#' = True
isCircuit '.' = True
isCircuit '|' = True
isCircuit '-' = True
isCircuit 'F' = True
isCircuit '7' = True
isCircuit 'L' = True
isCircuit 'J' = True
isCircuit _ = False

type Board = Vector (Vector Char)

parseRow :: Parser (Vector Char)
parseRow = do
    row <- takeWhile1P Nothing isCircuit
    _ <- char '\n'
    pure $ V.fromList row

parseBoard :: Parser Board
parseBoard = do
    rows <- some parseRow
    pure $ V.fromList rows

getBoard :: String -> Either String Board
getBoard input = first errorBundlePretty $ runParser parseBoard "" input

aboveSet :: [Char]
aboveSet = ['|', 'F', '7', '.']

belowSet :: [Char]
belowSet = ['|', 'L', 'J', '.']

leftSet :: [Char]
leftSet = ['-', 'F', 'L', '.']

rightSet :: [Char]
rightSet = ['-', '7', 'J', '.']

inSet :: [Char] -> Char -> Bool
inSet set c = c `elem` set

data Connection = UpCon (Int, Int) | DownCon (Int, Int) | RightCon (Int, Int) | LeftCon (Int, Int)
    deriving (Show, Eq)

connectionPos :: Connection -> (Int, Int)
connectionPos (UpCon p) = p
connectionPos (DownCon p) = p
connectionPos (LeftCon p) = p
connectionPos (RightCon p) = p

isFree :: Board -> Int -> Int -> Bool
isFree board row col =
    let wire = board V.! row V.! col
     in wire == '.'

isForced :: Board -> Connection -> Bool
isForced board = not . uncurry (isFree board) . connectionPos

mkConnectionGraph :: Board -> Vector ((Int, Int), Vector Connection)
mkConnectionGraph board =
    V.fromList
        [ ((row, col), (V.fromList . catMaybes) neigh)
        | row <- [0 .. V.length board - 1]
        , col <- [0 .. V.length (board V.! row) - 1]
        , let neigh =
                [ UpCon <$> con aboveSet (row - 1) col
                , RightCon <$> con rightSet row (col + 1)
                , DownCon <$> con belowSet (row + 1) col
                , LeftCon <$> con leftSet row (col - 1)
                ]
        ]
  where
    con set row col =
        board V.!? row >>= (V.!? col) >>= \c -> do
            guard (inSet set c)
            pure (row, col)

toWire :: Vector Connection -> Char
toWire [UpCon _, RightCon _] = 'L'
toWire [UpCon _, DownCon _] = '|'
toWire [UpCon _, LeftCon _] = 'J'
toWire [RightCon _, DownCon _] = 'F'
toWire [RightCon _, LeftCon _] = '-'
toWire [DownCon _, LeftCon _] = '7'
toWire _ = error "Not sorted properly"

getUpdates :: Board -> Vector ((Int, Int), Char)
getUpdates board = V.mapMaybe resolve (mkConnectionGraph board)
  where
    resolve (pos, possible)
        | not (uncurry (isFree board) pos) = Nothing
        | V.length forced > 2 = Nothing
        | V.length forced == 2 = Just (pos, toWire forced)
        | V.length possible == 2 = Just (pos, toWire possible)
        | otherwise = Nothing
      where
        forced = V.filter (isForced board) possible

applyUpdates :: Board -> Vector ((Int, Int), Char) -> Board
applyUpdates board updates = V.zipWith go board perRow
  where
    perRow =
        V.accumulate
            (flip (:))
            (V.replicate (V.length board) [])
            (V.map (\((r, c), ch) -> (r, (c, ch))) updates)

    go row [] = row
    go row us = row V.// reverse us

solve :: Board -> Board
solve board
    | V.null updates = board
    | otherwise = solve (applyUpdates board updates)
  where
    updates = getUpdates board

toMs :: Char -> Int
toMs '|' = 2
toMs '-' = 3
toMs 'F' = 5
toMs '7' = 7
toMs 'L' = 11
toMs 'J' = 13
toMs '.' = 0
toMs '#' = 0
toMs _ = error "Muuu"

printTime :: Board -> Int
printTime board =
    sum $
        map
            (\((row, col), c) -> (1 + row + col * 1000) * toMs c)
            [ ((row, col), board V.! row V.! col)
            | row <- [0 .. V.length board - 1]
            , col <- [0 .. V.length (board V.! row) - 1]
            ]

part1 :: Board -> Int
part1 = printTime . solve

part2 :: Board -> Int
part2 = const 0

main :: IO ()
main = do
    input <- readFile "inputs/day9.txt"
    board <- either die pure (getBoard input)
    print (part1 board)
    print (part2 board)
