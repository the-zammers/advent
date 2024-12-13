{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Day09 (day09) where

import Data.Char
import Data.List

data Block = File Int | Free
    deriving (Eq, Ord, Show, Read)

newtype Block' = File' Int
    deriving (Eq, Ord, Show, Read, Enum)

unBlock :: Block -> Int
unBlock (File a) = a
unBlock Free = 0

day09 :: String -> IO ()
day09 contents = do
    let processed = process contents
    -- print processed
    print $ sum $ zipWith (*) [0 ..] $ map unBlock $ partA processed

    let processed2 = process2 contents
    -- print $ processed2
    print $ sum $ map (\(File' idno, (len, index, _)) -> sum $ map (* idno) [index .. index + len - 1]) $ partB processed2

process :: String -> [Block]
process contents = concat $ go 0 True contents
  where
    go _ _ [] = []
    go index isFile ('\n' : xs) = go index isFile xs
    go index True (x : xs) = replicate (digitToInt x) (File index) : go (index + 1) False xs
    go index False (x : xs) = replicate (digitToInt x) (Free) : go index True xs

process2 :: String -> [(Block', (Int, Int, Bool))]
process2 contents = zip [File' 0 ..] $ go 0 True contents
  where
    go _ _ [] = []
    go index isFile ('\n' : xs) = go index isFile xs
    go index True (x : xs) = (digitToInt x, index, False) : go (index + digitToInt x) False xs
    go index False (x : xs) = go (index + digitToInt x) True xs

partA :: [Block] -> [Block]
partA disk = go 0 (length disk) disk reversed
  where
    reversed = reverse disk
    go m n _ _ | m == n = []
    go m n blocks (Free : xs) = go m (n - 1) blocks xs
    go m n (Free : blocks) (x : xs) = x : go (m + 1) (n - 1) blocks xs
    go m n (block : blocks) xs = block : go (m + 1) n blocks xs
    go _ _ _ _ = error "Invalid disk state reached!"

partB :: (Num a1, Ord a1) => [(a2, (a1, a1, Bool))] -> [(a2, (a1, a1, Bool))]
partB [] = []
partB disk = maybe (partB (init disk) ++ [lastFile]) (\pos -> partB $ insertAt (pos + 1) (lftype, (lflen, (\(_, (alen, aindex, _)) -> alen + aindex) (disk !! pos), True)) (init disk)) toInsert
  where
    lastFile@(lftype, (lflen, _lfindex, moved)) = last disk
    toInsert = if moved then Nothing else findIndex (\((_, (alen, aindex, _)), (_, (_blen, bindex, _))) -> bindex - (aindex + alen) >= lflen) (pairs disk)

pairs :: [a] -> [(a, a)]
pairs [] = []
pairs xs = zip xs (drop 1 xs)

insertAt :: Int -> a -> [a] -> [a]
insertAt i a ls
    | i < 0 = ls
    | otherwise = go i ls
  where
    go 0 xs = a : xs
    go n (x : xs) = x : go (n - 1) xs
    go _ [] = []
