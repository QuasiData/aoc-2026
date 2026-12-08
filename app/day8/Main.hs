module Main where

import Data.Bifunctor (first)
import Data.Char (isAlpha)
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

data PasswordSettings = PasswordSettings String Int Int
    deriving (Show, Eq)

parsePasswordSettings :: Parser PasswordSettings
parsePasswordSettings = do
    _ <- symbol "Seed:"
    se <- parseIdent
    _ <- char '\n'
    _ <- symbol "Password start:"
    st <- decimal
    _ <- char '\n'
    _ <- symbol "Password length:"
    le <- decimal
    pure $ PasswordSettings se st le

passwordSettings :: String -> Either String PasswordSettings
passwordSettings = (first errorBundlePretty) . (runParser parsePasswordSettings "")

performAlgo :: Int -> Int -> String -> [Char]
performAlgo offset len seed = map ((seed !!) . g) [offset .. offset + len - 1]
  where
    seedLen = length seed

    isqrt :: Int -> Int
    isqrt = (floor :: Double -> Int) . sqrt . fromIntegral

    g k = if k < seedLen then k else f (k - seedLen)

    f k =
        let r = (isqrt (seedLen * k + 1) - 1) `div` 2
            c = k - (r * (r + 1) `div` 2)
         in g (2 * r - c)

part1 :: PasswordSettings -> [Char]
part1 (PasswordSettings seed start len) = performAlgo (start - 1) len seed

part2 :: PasswordSettings -> [Char]
part2 (PasswordSettings seed start len) = performAlgo (start - 1 + 100000000000000) len seed

main :: IO ()
main = do
    input <- readFile "inputs/day8.txt"
    psw <- either die pure (passwordSettings input)
    print (part1 psw)
    print (part2 psw)
