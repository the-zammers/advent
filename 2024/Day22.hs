{-# LANGUAGE BinaryLiterals #-}

module Day22 (day22) where

import Data.Bits ((.&.), (.<<.), (.>>.), (.^.))
import qualified Data.Map as M
import Utils (nTimes)

day22 :: String -> IO ()
day22 contents = do
    print $ sum $ map (nTimes 2000 hash . read) $ lines contents
    print $ maximum $ M.unionsWith (+) $ map (getSequences . read) $ lines contents

hash :: Integer -> Integer
hash =
    (\x -> ((x .<<. 11) .^. x) .&. 0xFFFFFF)
        . (\x -> ((x .>>. 5) .^. x) .&. 0xFFFFFF)
        . (\x -> ((x .<<. 6) .^. x) .&. 0xFFFFFF)

getSequences :: Integer -> M.Map (Integer, Integer, Integer, Integer) Integer
getSequences = M.fromListWith (flip const) . take 1997 . extractSeqs . difflist . fmap (`mod` 10) . iterate hash
  where
    difflist (x : y : xys) = (y, y - x) : difflist (y : xys)
    difflist _ = error "difflist should only be run on infinite lists"
    extractSeqs ((_, a) : rest@((_, b) : (_, c) : (z, d) : _)) = ((a, b, c, d), z) : extractSeqs rest
    extractSeqs _ = error "extractSeqs should only be run on infinite lists"
