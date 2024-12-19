module Day19 (day19) where

import Data.List
import qualified Data.Map as M
import qualified Data.Set as S
import qualified Parser as P

data Color = White | Blue | Black | Red | Green
    deriving (Eq, Ord)

day19 :: String -> IO ()
day19 contents = do
    let (patterns, towels) = maybe (error "no parse") fst $ P.parse parser contents
    let ways = map (isConstructible patterns) towels
    print $ length $ filter (/= 0) $ ways
    print $ sum $ ways

parser :: P.Parser Maybe (S.Set [Color], [[Color]])
parser = [(ps, ts) | ps <- patterns, _ <- P.string "\n\n", ts <- towels]
  where
    patterns = S.fromList <$> P.sepBy pattern (P.string ", ")
    towels = P.sepBy pattern (P.char '\n')
    pattern = P.some color
    color = P.choice $ (\(a, b) -> P.char a >> pure b) <$> [('w', White), ('u', Blue), ('b', Black), ('r', Red), ('g', Green)]

isConstructible :: (Ord a) => S.Set [a] -> [a] -> Integer
isConstructible patterns = snd . go M.empty
  where
    go memo goal
        | null goal = (memo, 1)
        | M.member goal memo = (memo, memo M.! goal)
        | otherwise = (M.insert goal score memo'', score)
      where
        (memo'', score) = foldl' (\(memo', count) -> fmap (+ count) . maybe (memo', 0) (go memo') . flip stripPrefix goal) (memo, 0) patterns
