module Main (main) where

import Control.Monad (join)
import Shared

main :: IO ()
main =
  let answers = map (travelStrip Red . toColors) <$> input
   in mapM_ print =<< answers
