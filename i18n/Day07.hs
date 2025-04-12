module Day07 (day07) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Maybe (listToMaybe)
import qualified Data.Time as T
import qualified Data.Time.Zones as TZ
import qualified Data.Time.Zones.All as TZ
import qualified Parser as P
import qualified State as P

data Audit = Audit T.ZonedTime Int Int deriving (Show)

-- If ambiguous, just uses Halifax
data Locale = Halifax | Santiago deriving (Eq, Show)

localeToTZ :: Locale -> TZ.TZ
localeToTZ Halifax = TZ.tzByLabel TZ.America__Halifax
localeToTZ Santiago = TZ.tzByLabel TZ.America__Santiago

day07 :: String -> IO ()
day07 = print . evaluate . map fixRecord . maybe (error "no parse") fst . P.parse parser

parser :: P.Parser Maybe [Audit]
parser = P.sepEndBy (Audit <$> timestamp <*> duration <*> duration) (P.char '\n')
  where
    timestamp = P.StateM $ listToMaybe <$> T.readSTime False T.defaultTimeLocale "%FT%T%Q%Ez"
    duration = P.skipSomeTill P.whitespace P.nat

getLocale :: T.ZonedTime -> (Locale, T.UTCTime)
getLocale (T.ZonedTime lt tz) = maybe (error "neither halifax nor santiago") id $ isLocale Halifax <|> isLocale Santiago
  where
    isLocale locale = case TZ.localTimeToUTCFull (localeToTZ locale) lt of
        TZ.LTUUnique utc tz' -> guard (T.timeZoneMinutes tz == T.timeZoneMinutes tz') >> pure (locale, utc)
        _ -> error "isLocale: no time zone or ambiguous conversion"

fixRecord :: Audit -> T.ZonedTime
fixRecord (Audit ts x y) = T.ZonedTime (TZ.utcToLocalTimeTZ tz utc') (TZ.timeZoneForUTCTime tz utc')
  where
    (locale, utc) = getLocale ts
    tz = localeToTZ locale
    utc' = T.addUTCTime (fromIntegral $ 60 * (x - y)) utc

evaluate :: [T.ZonedTime] -> Int
evaluate = sum . zipWith (*) [1 ..] . map (T.todHour . T.localTimeOfDay . T.zonedTimeToLocalTime)
