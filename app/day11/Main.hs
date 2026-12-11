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

decimal :: Parser Integer
decimal = lexeme (L.signed (pure ()) L.decimal)

parseIdent :: Parser String
parseIdent = lexeme (some (satisfy isAlpha))

data Cond
    = Lt Integer
    | Gt Integer
    deriving (Show, Eq)

data Operation
    = Add Integer
    | Sub Integer
    deriving (Show, Eq)

data Instruction = Instruction Operation (Maybe Cond)
    deriving (Show, Eq)

parseOperation :: Parser Operation
parseOperation =
    choice
        [ Add <$> (symbol "acc" *> char '+' *> decimal)
        , Sub <$> decimal <* char '-' <* symbol "acc"
        ]

parseCond :: Parser Cond
parseCond = symbol "acc" *> (parseCmp <*> decimal)
  where
    parseCmp = Lt <$ char '<' <|> Gt <$ char '>'

parseInstruction :: Parser Instruction
parseInstruction = do
    _ <- symbol "acc"
    _ <- char '='
    Instruction <$> parseOperation <*> optional (symbol "if" *> parseCond)

parseInstructions :: Parser [Instruction]
parseInstructions = do
    insts <- sepEndBy parseInstruction (char '\n')
    eof
    pure insts

instructions :: String -> Either String [Instruction]
instructions = first errorBundlePretty . runParser parseInstructions ""

executeInstructions :: Integer -> [Instruction] -> Integer
executeInstructions start ins = go ins start
  where
    go [] acc = acc
    go (i : is) acc =
        case i of
            Instruction (Add op) Nothing -> go is (acc + op)
            Instruction (Add op) (Just (Gt num)) -> go is (if acc > num then acc + op else acc)
            Instruction (Add op) (Just (Lt num)) -> go is (if acc < num then acc + op else acc)
            Instruction (Sub op) Nothing -> go is (op - acc)
            Instruction (Sub op) (Just (Gt num)) -> go is (if acc > num then op - acc else acc)
            Instruction (Sub op) (Just (Lt num)) -> go is (if acc < num then op - acc else acc)

part1 :: [Instruction] -> Integer
part1 = executeInstructions 2026

part2 :: [Instruction] -> Int
part2 = const 0

main :: IO ()
main = do
    input <- readFile "inputs/day11.txt"
    is <- either die pure (instructions input)
    print (part1 is)
    print (part2 is)
