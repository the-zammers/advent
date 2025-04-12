module Intcode
    ( Memory
    , Program
    , parseMemory
    , execute
    , executeWith
    , getMemory
    ) where

import qualified Data.Array as A
import qualified Parser as P
import qualified State as S

type Memory = A.Array Integer Integer
type Program = S.State (Integer, Memory)

parseMemory :: String -> Memory
parseMemory = maybe (error "no parse") fst . P.parse intcodeParser
  where
    intcodeParser = [A.listArray (0, toInteger $ length cells - 1) cells | cells <- P.sepBy P.nat (P.char ',')]

execute :: Program ()
execute = do
    (ptr, mem) <- S.fetch @_ @(Integer, Memory)
    case mem A.! ptr of
        1 -> S.set (ptr + 4, mem A.// [(mem A.! (ptr + 3), mem A.! (mem A.! (ptr + 1)) + mem A.! (mem A.! (ptr + 2)))]) >> execute
        2 -> S.set (ptr + 4, mem A.// [(mem A.! (ptr + 3), mem A.! (mem A.! (ptr + 1)) * mem A.! (mem A.! (ptr + 2)))]) >> execute
        99 -> pure ()

executeWith :: Memory -> ((), (Integer, Memory))
executeWith initial = S.runState execute (0, initial)

getMemory :: (a, (Integer, Memory)) -> Memory
getMemory = snd . snd
