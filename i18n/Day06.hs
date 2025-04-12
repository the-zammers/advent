module Day06 (day06) where

import Data.Bifunctor (bimap, second)
import qualified Data.ByteString.Lazy.Char8 as BC
import Data.Int (Int64)
import Data.List (find, findIndex)
import Data.Maybe (fromJust)
import qualified Data.Text.Lazy as T
import qualified Data.Text.Lazy.Encoding as T

data Clue = Clue {len :: Int64, hint :: (Int64, Char)} deriving (Show)

day06 :: T.Text -> IO ()
day06 =
    print
        . (maybe (error "no solution") sum . uncurry mapM)
        . bimap (makeSolver . ungarble 5 . ungarble 3) (map (formatClue . T.stripStart))
        . (splitAtFirst T.empty . T.split (== '\n'))

formatClue :: T.Text -> Clue
formatClue t = Clue (T.length t) $ fromJust . find ((/= '.') . snd) $ zip [0 ..] $ T.unpack t

splitAtFirst :: (Eq a) => a -> [a] -> ([a], [a])
splitAtFirst x = second (drop 1) . break (x ==)

ungarble :: Int -> [T.Text] -> [T.Text]
ungarble n = zipWith id (cycle (replicate (n - 1) id ++ [fixOne]))
  where
    fixOne = T.decodeUtf8 . BC.pack . T.unpack

makeSolver :: [T.Text] -> (Clue -> Maybe Int)
makeSolver dict clue = succ <$> findIndex fits dict
  where
    fits word = T.length word == len clue && uncurry ((==) . T.index word) (hint clue)
