module Day01 (day01) where

import Control.Monad ((<=<))
import Data.Bifunctor (first)
import Data.Bitraversable (bitraverse)
import Data.List (uncons)
import Data.Maybe (fromMaybe)
import Data.Monoid (Sum (..))
import Text.Read (readMaybe)

data Direction = L | R
    deriving (Eq, Show)

day01 :: String -> IO ()
day01 contents = do
    let parsed = fromMaybe @[(Direction, Integer)] (error "parse failure") $ traverse (bitraverse (\case 'L' -> Just L; 'R' -> Just R; _ -> Nothing) readMaybe <=< uncons) $ lines contents
    -- let parsed = fromMaybe @[(Direction, Integer)] (error "parse failure") $ traverse (\case ('L' : s) -> (L,) <$> readMaybe s; ('R' : s) -> (R,) <$> readMaybe s; _ -> Nothing) $ lines contents

    let ((Sum realZeroes, Sum passedZeroes), _) = myfoldl helper 50 parsed
    print $ realZeroes
    print $ realZeroes + passedZeroes

helper :: Integer -> (Direction, Integer) -> ((Sum Integer, Sum Integer), Integer)
helper curr (L, n) = ((if (curr - n) `mod` 100 == 0 then 1 else 0, Sum (n `div` 100) + if curr `mod` 100 < (n `mod` 100) && curr `mod` 100 > 0 then 1 else 0), curr - n)
helper curr (R, n) = ((if (curr + n) `mod` 100 == 0 then 1 else 0, Sum (n `div` 100) + if curr `mod` 100 > 100 - (n `mod` 100) then 1 else 0), curr + n)

myfoldl :: (Monoid c) => (b -> a -> (c, b)) -> b -> [a] -> (c, b)
myfoldl f z = let f' (c, b) a = first (c <>) (f b a) in foldl f' (mempty, z)
