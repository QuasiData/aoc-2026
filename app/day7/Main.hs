module Main where

import Data.Bifunctor (first)
import Data.Char (isAlpha)
import Data.Map qualified as M
import Data.Void (Void)
import System.Exit (die)
import Text.Megaparsec
import Text.Megaparsec.Char (eol, hspace1)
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

data RawPosition = RawAbsolute String Int Int | RawRelative String String Int Int | RawBetween String String String
    deriving (Show, Eq)

parseName :: Parser String
parseName = lexeme (some (satisfy isAlpha))

parseHeader :: Parser String
parseHeader = do
    name <- parseName
    _ <- symbol "is"
    pure name

parseAbsolute :: String -> Parser RawPosition
parseAbsolute name = do
    _ <- symbol "at"
    x <- decimal
    _ <- char ','
    y <- decimal

    pure (RawAbsolute name x y)

parseRelative :: String -> Parser RawPosition
parseRelative name = do
    x <- decimal
    _ <- char ','
    y <- decimal
    _ <- symbol "from"
    name' <- parseName

    pure (RawRelative name name' x y)

parseBetween :: String -> Parser RawPosition
parseBetween name = do
    _ <- symbol "between"
    name' <- parseName
    _ <- symbol "and"
    name'' <- parseName

    pure (RawBetween name name' name'')

parseRawPosition :: Parser RawPosition
parseRawPosition = do
    name <- parseHeader
    choice [parseAbsolute name, parseRelative name, parseBetween name]

parseRawPositions :: Parser [RawPosition]
parseRawPositions = parseRawPosition `sepEndBy` eol <* eof

rawPositions :: String -> Either String [RawPosition]
rawPositions = first errorBundlePretty . runParser parseRawPositions ""

type Point = (Rational, Rational)
type Equation = (M.Map String Rational, Point)

toEquation :: RawPosition -> Equation
toEquation = \case
    RawAbsolute name x y -> equation [(name, 1)] (fromIntegral x, fromIntegral y)
    RawRelative to from x y -> equation [(to, 1), (from, -1)] (fromIntegral x, fromIntegral y)
    RawBetween from left right -> equation [(from, 2), (left, -1), (right, -1)] (0, 0)
  where
    equation terms rhs = (M.filter (/= 0) $ M.fromListWith (+) terms, rhs)

reduce :: [Equation] -> Either String [Equation]
reduce = go []
  where
    go done [] = Right done
    go done (row@(cs, rhs) : rest)
        | M.null cs =
            if rhs == (0, 0)
                then go done rest
                else Left "Inconsisent equations"
        | otherwise =
            let (v, c) = M.findMin cs
                pivot = scale (recip c) row

                elim r@(as, _) =
                    case M.lookup v as of
                        Nothing -> r
                        Just a -> add r (scale (-a) pivot)
             in go (pivot : map elim done) (map elim rest)

    scale k (cs, (x, y)) = (M.map (* k) cs, (k * x, k * y))

    add (as, (x, y)) (bs, (u, v)) =
        (M.filter (/= 0) $ M.unionWith (+) as bs, (x + u, y + v))

solve :: [RawPosition] -> Either String (M.Map String Point)
solve rps = do
    rows <- reduce (map toEquation rps)
    pure $
        M.fromList
            [ (name, point)
            | (cs, point) <- rows
            , [(name, 1)] <- [M.toList cs]
            ]

solution :: String -> [RawPosition] -> Point
solution name rps = case fmap (M.lookup name) $ solve rps of
    Right (Just p) -> p
    Left err -> error err
    _ -> error "part1: failed"

part1 :: [RawPosition] -> Point
part1 = solution "SHOVEL"

part2 :: [RawPosition] -> Point
part2 = solution "X"

main :: IO ()
main = do
    input <- readFile "inputs/day7.txt"
    rps <- either die pure (rawPositions input)

    print (part1 rps)
    print (part2 rps)
