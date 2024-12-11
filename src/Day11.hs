{-# LANGUAGE TupleSections #-}

module Day11 (day11) where

import qualified Data.IntMap as M

day11 :: String -> IO ()
day11 contents = do
    let blinks = iterate blink $ getStones contents
    print $ sum $ blinks !! 25
    print $ sum $ blinks !! 75

getStones :: String -> M.IntMap Integer
getStones = toFreqList . map read . words
  where
    toFreqList = M.fromListWith (+) . map (,1)

blink :: M.IntMap Integer -> M.IntMap Integer
blink = M.foldrWithKey eachStone M.empty
  where
    eachStone k n
        | k == 0 = M.insertWith (+) 1 n
        | even digitCount = M.insertWith (+) left n . M.insertWith (+) right n
        | otherwise = M.insertWith (+) (k * 2024) n
      where
        digitCount = floor @Double @Int $ 1 + logBase 10 (fromIntegral k)
        (left, right) = k `divMod` (10 ^ (digitCount `div` 2))
