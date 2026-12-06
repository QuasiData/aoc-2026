module Main where

import Data.Bifunctor (first)
import Data.Function (on)
import Data.IntMap.Strict qualified as IM
import Data.IntSet qualified as IS
import Data.List (sortBy, uncons)
import Data.Maybe (mapMaybe)
import Data.Set qualified as S
import Data.Void (Void)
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

data Connection = Connection Int [Int]
    deriving (Show, Eq)

parseConnection :: Parser Connection
parseConnection = do
    node <- L.decimal
    sc
    _ <- char '-'
    vertices <- sepBy L.decimal (char ',')
    pure $ Connection node vertices

parseConnections :: Parser [Connection]
parseConnections = do
    endBy parseConnection (char '\n')

connections :: String -> Either String [Connection]
connections input = first errorBundlePretty $ runParser parseConnections "" input

type Graph = IM.IntMap IS.IntSet

mkGraph :: [Connection] -> Graph
mkGraph cs =
    IM.fromListWith IS.union $
        [ (n, IS.fromList ns)
        | Connection n ns <- cs
        ]
            ++ [ (n, IS.singleton node)
               | Connection node nodes <- cs
               , n <- nodes
               ]

djikstra :: Graph -> Int -> IM.IntMap Int
djikstra graph source = go (S.singleton (0, source)) (IM.singleton source 0)
  where
    go !queue !dists =
        case S.minView queue of
            Nothing -> dists
            Just ((d, u), rest)
                | d > dists IM.! u -> go rest dists
                | otherwise ->
                    let edges = IM.findWithDefault IS.empty u graph
                        (queue', dists') = foldl' (relax d) (rest, dists) (IS.toList edges)
                     in go queue' dists'

    relax d (!queue, !dists) v =
        let alt = d + 1
         in case IM.lookup v dists of
                Just old | old <= alt -> (queue, dists)
                _ -> (S.insert (alt, v) queue, IM.insert v alt dists)

part1 :: [Connection] -> Int
part1 = fst . shortest . combine . distFromCorners . mkGraph
  where
    distFromCorners g = [djikstra g x | (x, xs) <- IM.toList g, IS.size xs == 2]

    combine dists = foldl' (IM.unionWith max) IM.empty dists

    shortest dists =
        case uncons $ sortBy (compare `on` snd) (IM.toList dists) of
            Just (d, _) -> d
            _ -> error "Bug"

data Corner = Corner
    { topLeft :: Int
    , topRight :: Int
    , botLeft :: Int
    }
    deriving (Show, Eq)

part2 :: [Connection] -> Maybe (Int, Int)
part2 input =
    let g = mkGraph input
        cs = [x | (x, xs) <- IM.toList g, IS.size xs == 2]
        corners =
            [ Corner x y z
            | x <- cs
            , y <- cs
            , z <- cs
            , x /= y && x /= z && z /= y
            , let dist = djikstra g x
            , IM.lookup y dist == IM.lookup y dist
            ]
        dists = IM.fromList (map (\key -> (key, djikstra g key)) cs)
        quads = (filter correct . map translate . mapMaybe (toDistances dists)) corners
     in case quads of
            ((_, _, _, coord) : _) -> Just coord
            _ -> Nothing
  where
    translate ((x1, y1), (x2, y2), (x3, y3), (x2026, y2026)) =
        let dx = 47 - x1
            dy = 30 - y1
         in ((47, 30), (x2 + dx, y2 + dy), (x3 + dx, y3 + dy), (x2026 + dx, y2026 + dy))

    correct :: ((Int, Int), (Int, Int), (Int, Int), (Int, Int)) -> Bool
    correct ((47, 30), (29, 59), (56, 35), _) = True
    correct _ = False

    toDistances dists c =
        case (findCoord 1 dists c, findCoord 2 dists c, findCoord 3 dists c, findCoord 2026 dists c) of
            (Just x, Just y, Just z, Just w) -> Just (x, y, z, w)
            _ -> Nothing

    findCoord node dists (Corner tl tr bl) = do
        dtl <- IM.lookup tl dists
        dtr <- IM.lookup tr dists
        dbl <- IM.lookup bl dists

        w <- IM.lookup tr dtl
        h <- IM.lookup bl dtl
        d1 <- IM.lookup node dtl
        d2 <- IM.lookup node dtr
        d3 <- IM.lookup node dbl

        let x = (d1 - d2 + w) `div` 2
            y = (d1 - d3 + h) `div` 2

        pure (x, y)

main :: IO ()
main = do
    input <- readFile "inputs/day6.txt"
    cs <- either die pure (connections input)

    print (part1 cs)
    print (part2 cs)
