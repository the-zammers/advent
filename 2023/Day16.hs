module Day16 where

import Paths_advent (getDataFileName)

day16 :: IO ()
day16 = do
  contents <- init . lines <$> (getDataFileName "day16.txt" >>= readFile)
  putStrLn $ unlines contents
