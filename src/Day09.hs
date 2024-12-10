{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Day09 (day09) where

import Data.Char
import Data.List
import Data.Maybe

data Block = File Int | Free
    deriving (Eq, Ord, Show, Read)

unBlock (File a) = a
unBlock Free = 0

data Block' = Block' {idno :: Int, index :: Int, len :: Int}
    deriving (Eq, Show, Read)

myInsert :: Block' -> [Block'] -> Maybe [Block']
myInsert y xs = sequenceA $ go 0 xs
  where
    go i (x : xs)
        | index x - i >= len y = Just <$> y{index = i} : x : xs
        | otherwise = Just x : go (i + len x) xs
    go i [] = [Nothing]

day09 :: Maybe String -> IO ()
day09 Nothing = error "input required"
day09 (Just contents) = do
    let processed = process contents
    print processed
    print $ sum $ zipWith (*) [0 ..] $ map unBlock $ partA processed

{-
    let processed2 = process2 contents
    -- print $ processed2
    print $ partB processed2
    print $ sum $ zipWith (*) [0 ..] $ map unBlock $ concatMap (\x -> replicate (len x) (file x)) $ partB processed2
-}
process :: String -> [Block]
process contents = concat $ go 0 True contents
  where
    go _ _ [] = []
    go index isFile ('\n' : xs) = go index isFile xs
    go index isFile@True (x : xs) = replicate (digitToInt x) (File index) : go (index + 1) False xs
    go index isFile@False (x : xs) = replicate (digitToInt x) (Free) : go index True xs

{-
process2 :: String -> [Block']
process2 contents = zipWith (\n x -> x{idno = n}) [0 ..] $ go 0 True contents
  where
    go _ _ [] = []
    go i isFile ('\n' : xs) = go i isFile xs
    go i isFile@True (x : xs) = Block'{index = i, len = digitToInt x} : go (i + digitToInt x) False xs
    go i isFile@False (x : xs) = go (i + digitToInt x) True xs
-}
partA :: [Block] -> [Block]
partA disk = go 0 (length disk) disk reversed
  where
    reversed = reverse disk
    go m n _ _ | m == n = []
    go m n blocks (Free : xs) = go m (n - 1) blocks xs
    go m n (Free : blocks) (x : xs) = x : go (m + 1) (n - 1) blocks xs
    go m n (block : blocks) xs = block : go (m + 1) n blocks xs

{-
partB :: [Block'] -> [Block']
partB disk = go [0 .. 9] disk
  where
    go [] disk = []
    go (todo : todos) disk = maybe (go todos disk) (\disk' -> go todos $ removeSecond toMove disk') $ myInsert toMove disk
      where
        toMove = fromJust $ find ((== todo) . idno) disk
        rest = filter ((/= todo) . idno) disk
    clean ((Free, (m, False)) : (Free, (n, False)) : xs) = clean ((Free, (m + n, False)) : xs)
    clean (x : xs) = x : clean xs
    clean [] = []
-}
removeSecond, removeFirst :: (Eq a) => a -> [a] -> [a]
removeSecond _ [] = []
removeSecond a (x : xs)
    | x == a = x : removeFirst a xs
    | otherwise = x : removeSecond a xs
removeFirst _ [] = []
removeFirst a (x : xs)
    | a == x = xs
    | otherwise = x : removeFirst a xs

pairs :: [a] -> [(a, a)]
pairs [] = []
pairs xs = zip xs (tail xs)

insertAt :: Int -> a -> [a] -> [a]
insertAt i a ls
    | i < 0 = ls
    | otherwise = go i ls
  where
    go 0 xs = a : xs
    go n (x : xs) = x : go (n - 1) xs
    go _ [] = []
