module Main (main) where

import Data.List (sort, sortBy)
import GHC.Base (join)
import Shared

main :: IO ()
main = join $ print . solve_2 <$> input

solve_2 :: [Int] -> Int
solve_2 a =
  let counts = count . sort $ a
      orderly :: [(a, Int)] -> [(a, Int)]
      orderly = sortBy (\(_, x) (_, y) -> compare x y)
   in product . map fst . take 3 . orderly $ counts
