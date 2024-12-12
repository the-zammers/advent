module Day17 where

import Paths_advent (getDataFileName)

day17 :: IO ()
day17 = do
  contents <- init . lines <$> (getDataFileName "day17.txt" >>= readFile)
  putStrLn $ unlines contents
