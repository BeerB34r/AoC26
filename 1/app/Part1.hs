module Main (main) where

import Data.List (sort, sortBy)
import GHC.Base (join)
import Shared

main :: IO ()
main = join $ print . solve_1 <$> input

solve_1 :: [Int] -> Int
solve_1 a =
  let counts = count . sort $ a
      orderly :: [(a, Int)] -> [(a, Int)]
      orderly = sortBy (\(_, x) (_, y) -> compare y x)
   in product . map fst . take 3 . orderly $ counts
