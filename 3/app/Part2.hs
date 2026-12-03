module Main (main) where

import Shared

-- we can count the orthogonal squares just fine, theyre quite simple, and then
-- afterwards _only_ count the 'askew' squares
--
-- ...surely
countAskewSquares :: Pos -> TileGrid -> Int
countAskewSquares (x, y) g =
  let searchSpace = getTrees $ drop (x + 1) g
   in undefined

solve :: TileGrid -> Int
solve = countAskewSquares (0, 1)

main :: IO ()
main = print . solve . head =<< input
