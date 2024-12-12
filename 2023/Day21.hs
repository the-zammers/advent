module Day21 where

import Paths_advent (getDataFileName)

day21 :: IO ()
day21 = do
  contents <- init . lines <$> (getDataFileName "day21.txt" >>= readFile)
  putStrLn $ unlines contents
