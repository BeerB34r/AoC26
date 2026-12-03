module Main (main) where

import Shared

-- columnWithIndex = zip [(x + 1) ..] column'

solve :: TileGrid -> Int
solve g = sum . map (`countOrthSquares` g) . getTrees $ g

main :: IO ()
main = print . solve . head =<< input
