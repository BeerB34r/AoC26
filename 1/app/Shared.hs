module Shared (count, input) where

import Data.List (nub)
import System.Environment (getArgs)

count :: (Eq a) => [a] -> [(a, Int)]
count a =
  let getCount x xs = length . filter (== x) $ xs
   in nub . map (\x -> (x, getCount x a)) $ a

input :: IO [Int]
input =
  let parse [file] = readFile file
      parse _ = error "invalid input"
      transform :: String -> [Int]
      transform = map read . lines
      inputFile = parse =<< getArgs
   in transform <$> inputFile
