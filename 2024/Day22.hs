{-# LANGUAGE BinaryLiterals #-}

module Day22 (day22) where

import Data.Bits
import Data.Function (on)
import Data.List
import qualified Data.Map as M
import Data.Semigroup

type Sequence = (Integer, Integer, Integer, Integer)

day22 :: String -> IO ()
day22 contents = do
    print $ sum $ map (appEndo (stimes 2000 (Endo hash)) . read) $ lines contents
    print $ maximum $ M.unionsWith (+) $ map (getSequences . read) $ lines contents

hash :: Integer -> Integer
hash =
    (\x -> ((x .<<. 11) .^. x) .&. 0xFFFFFF)
        . (\x -> ((x .>>. 5) .^. x) .&. 0xFFFFFF)
        . (\x -> ((x .<<. 6) .^. x) .&. 0xFFFFFF)

getSequences :: Integer -> M.Map Sequence Integer
getSequences seed = M.fromListWith (flip const) . take 1997 . extractSeqs . diff . fmap (`mod` 10) . iterate hash
  where
    diff (x : y : xys) = (y, y - x) : difflist (y : xys)
    extractSeqs ((_, a) : rest@((_, b) : (_, c) : (z, d) : _)) = ((a, b, c, d), z) : extractSeqs rest
