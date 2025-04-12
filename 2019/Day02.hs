module Day02 (day02) where

import qualified Data.Array as A
import Data.List (find)
import qualified Intcode as I

day02 :: String -> IO ()
day02 contents = do
    let parsed = I.parseMemory contents
    print $ runWithInput parsed 12 2
    maybe (error "no noun-verb pair found") (\(n, v) -> print $ 100 * n + v) $ find ((== 19690720) . uncurry (runWithInput parsed)) $ liftA2 (,) [0 .. 99] [0 .. 99]

runWithInput :: I.Memory -> Integer -> Integer -> Integer
runWithInput initial noun verb = (A.! 0) $ I.getMemory $ I.executeWith $ initial A.// [(1, noun), (2, verb)]
