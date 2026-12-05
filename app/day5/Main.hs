module Main where

import Control.Monad (replicateM)
import Data.Bifunctor (first)
import Data.IntSet qualified as IS
import Data.List (nub)
import Data.Void (Void)
import Numeric (showOct)
import System.Exit (die)
import Text.Megaparsec
import Text.Megaparsec.Char (space1)
import Text.Megaparsec.Char.Lexer qualified as L

type Parser = Parsec Void String

sc :: Parser ()
sc = L.space space1 empty empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

char :: Char -> Parser Char
char = lexeme . single

symbol :: String -> Parser String
symbol = L.symbol sc

data Button
    = Append Int
    | Mul Int
    | Div Int
    | Change Int Int
    | Oct
    | Bksp
    deriving (Show, Eq)

parseButtons :: Parser [Button]
parseButtons =
    many $
        between (char '[') (char ']') $
            choice
                [ Mul <$> (char '*' *> L.decimal)
                , try (Change <$> L.decimal <* symbol "->" <*> L.decimal)
                , Append <$> L.decimal
                , Div <$> (char '/' *> L.decimal)
                , Oct <$ symbol "oct"
                , Bksp <$ symbol "bksp"
                ]

parseMicrowave :: String -> Either String [Button]
parseMicrowave input = first errorBundlePretty $ runParser parseButtons "" input

countDigits :: Int -> Int
countDigits 0 = 0
countDigits n = 1 + countDigits (n `div` 10)

changeNumber :: (Int -> Int) -> Int -> Int
changeNumber f n = go n 0 0
  where
    go x y acc
        | y == countDigits n = f acc
        | otherwise = go (x `div` 10) (y + 1) (acc + 10 ^ y * f (x `mod` 10))

applyButton :: Button -> Int -> Int
applyButton (Append y) x = x * 10 ^ countDigits y + y
applyButton (Mul y) x = x * y
applyButton (Div y) x = x `div` y
applyButton (Change y z) x = changeNumber (\n -> if n == y then z else n) x
applyButton Oct x = read $ showOct x ""
applyButton Bksp x = x `div` 10

part1 :: [Button] -> Int
part1 buttons =
    let combos = [xs | k <- [1 .. 3], xs <- replicateM k buttons]
     in sum $ nub $ map (foldl' (\n b -> applyButton b n) 0) combos

part2 :: [Button] -> Int
part2 buttons = IS.foldl' (+) 0 $ go 0 IS.empty
  where
    go n is
        | n >= 10000 = is
        | n `IS.member` is = is
        | otherwise =
            let seen = IS.insert n is
                bs = [applyButton b n | b <- buttons]
             in foldl' (\seen' n' -> go n' seen') seen bs

main :: IO ()
main = do
    input <- readFile "inputs/day5.txt"
    buttons <- either die pure (parseMicrowave input)
    print (part1 buttons)
    print (part2 buttons)
