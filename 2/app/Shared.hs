module Shared where

import System.Environment (getArgs)

data Color = Red | Orange | Yellow | Green | Blue | Violet deriving (Ord, Eq, Show)

toColor :: Char -> Color
toColor c
  | c == 'r' = Red
  | c == 'o' = Orange
  | c == 'y' = Yellow
  | c == 'g' = Green
  | c == 'b' = Blue
  | c == 'v' = Violet
  | otherwise = error $ "invalid color '" ++ [c] ++ "'"

toColors :: [Char] -> [Color]
toColors = map toColor

track :: [Color]
track = cycle [Red, Orange, Yellow, Green, Blue, Violet]

travel :: Color -> Color -> (Color, Int)
travel start end =
  let startPoint = dropWhile (/= start) track
      stepSize = (+ 1) . length . takeWhile (/= end) . drop 1 $ startPoint
      nextColor = startPoint !! stepSize
   in (nextColor, stepSize)

travelStrip :: Color -> [Color] -> Int
travelStrip start a =
  let traveler :: (Color, Int) -> Color -> (Color, Int)
      traveler (s, acc) e =
        let (newStart, distance) = travel s e
         in (newStart, distance + acc)
   in snd . foldl traveler (start, 0) $ a

input :: IO [String]
input =
  let file = readFile . head =<< getArgs
      inputLines = lines <$> file
   in inputLines
