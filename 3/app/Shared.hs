module Shared where

import Data.List (transpose)
import GHC.Float (int2Float)
import System.Environment (getArgs)

data Tile = Ground | Tree deriving (Eq, Ord)

instance Show Tile where
  show t
    | t == Ground = "."
    | t == Tree = "#"
    | otherwise = undefined -- impossible

type TileGrid = [[Tile]]

type Pos = (Int, Int)

distance :: Pos -> Pos -> Float
distance (p1, p2) (q1, q2) =
  let unsqrt'd :: Float
      unsqrt'd = int2Float $ (((abs (p1 - q1)) ^ (2 :: Integer)) + ((abs (p2 - q2)) ^ (2 :: Integer)))
   in sqrt unsqrt'd

getTrees :: TileGrid -> [Pos]
getTrees g =
  let withIndexes = concatMap (\(x, a) -> map (\(y, t) -> (x, y, t)) a) . zip [0 ..] $ (map (zip [0 ..]) g)
      filtered = filter (\(_, _, t) -> t == Tree) withIndexes
   in map (\(x, y, _) -> (y, x)) filtered

countOrthSquares :: Pos -> TileGrid -> Int
countOrthSquares (x, y) g =
  let rights = drop (x + 1) . zip [0 ..] $ g !! y
      downs = drop (y + 1) . zip [0 ..] $ transpose g !! x
      candidateXs = map fst . filter (\(_, t) -> t == Tree) $ rights
      candidateYs = map fst . filter (\(_, t) -> t == Tree) $ downs
      -- assumes the top left, top right and bottom left all are Trees
      isSquare x' y' = g !! y' !! x' == Tree && distance (x, y) (x, y') == distance (x, y) (x', y)
   in length . filter id . concatMap (\x -> map (isSquare x) candidateYs) $ candidateXs

toTile :: Char -> Tile
toTile c
  | c == '.' = Ground
  | c == '#' = Tree
  | otherwise = error $ "undefined tile type: '" ++ [c] ++ "'"

strToTile :: [Char] -> [Tile]
strToTile = map toTile

input :: IO [[[Tile]]]
input =
  let raw = getArgs >>= mapM readFile
      split = map (map strToTile . lines) <$> raw
   in split
