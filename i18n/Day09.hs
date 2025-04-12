module Day09 (day09) where

import qualified Data.Map.Strict as M
import qualified Data.Time as T
import qualified Parser as P

type Date = String

day09 :: String -> IO ()
day09 =
    putStrLn
        . unwords
        . (M.keys . M.filter wroteNineEleven . makeDict)
        . (maybe (error "no parse") fst . P.parse parser)

parser :: P.Parser Maybe [(Date, [String])]
parser = P.sepBy line (P.char '\n')
  where
    line = [(d, ns) | d <- date, _ <- P.string ": ", ns <- names]
    date = P.replicateM 8 P.item
    names = P.sepBy P.word (P.string ", ")

makeDict :: [(Date, [String])] -> M.Map String [Date]
makeDict = M.fromListWith (++) . concatMap (\(d, ss) -> map (,[d]) ss)

wroteNineEleven :: [Date] -> Bool
wroteNineEleven dates =
    maybe (error $ "no valid format: " ++ show dates) (elem target)
        $ foldMap (\format -> traverse (attemptParse format) dates)
        $ [("%d-%m-%y"), ("%m-%d-%y"), ("%y-%m-%d"), ("%y-%d-%m")]
  where
    attemptParse = T.parseTimeM False T.defaultTimeLocale
    target = T.fromGregorian 2001 9 11
