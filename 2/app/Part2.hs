module Main (main) where

import Data.List (maximumBy, nub)
import Shared

getFarthest :: Color -> [Color] -> (Color, Int, [Color])
getFarthest start a =
  let candidates = nub a
      withLen = map (\x -> (fst . travel start $ x, snd . travel start $ x, x)) candidates
      maxed = maximumBy (\(_, x, _) (_, y, _) -> compare x y) $ withLen
      removeUsed c =
        let headOfList = takeWhile (/= c) a
            tailOfList = drop 1 . dropWhile (/= c) $ a
         in headOfList ++ tailOfList
      first (x, _, _) = x
      second (_, x, _) = x
      third (_, _, x) = x
   in (first maxed, second maxed, removeUsed (third maxed))

getFarthestStrip :: Color -> [Color] -> Int
getFarthestStrip _ [] = 0
getFarthestStrip c a =
  let (nextStart, dist, nextArray) = getFarthest c a
   in dist + (getFarthestStrip nextStart nextArray)

main :: IO ()
main =
  let answers = map (getFarthestStrip Red . toColors) <$> input
   in mapM_ print =<< answers
