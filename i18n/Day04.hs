module Day04 (day04) where

import Data.Maybe (listToMaybe)
import qualified Data.Time as T
import qualified Data.Time.Zones as T
import qualified Parser as P
import qualified State as P

data Trip = Trip {departure :: TimeInfo, arrival :: TimeInfo} deriving (Show)
data TimeInfo = TimeInfo {iana :: String, time :: T.LocalTime} deriving (Show)

day04 :: String -> IO ()
day04 = (print . sum =<<) . traverse tripLength . maybe (error "no parse") fst . P.parse format

tripLength :: Trip -> IO Int
tripLength (Trip a b) = ((`div` 60) . round) <$> (T.diffUTCTime <$> localToUTC b <*> localToUTC a)
  where
    localToUTC (TimeInfo i t) = flip T.localTimeToUTCTZ t <$> T.loadSystemTZ i

format :: P.Parser Maybe [Trip]
format = P.sepBy trip (P.char '\n')
  where
    trip = [Trip a b | a <- timeinfo "Departure:", b <- timeinfo "Arrival:"]
    timeinfo s = [TimeInfo p q | _ <- P.string s, _ <- whitespace, p <- P.manyTill P.item whitespace, q <- timestamp, _ <- P.char '\n']
    whitespace = P.some (P.char ' ')
    timestamp = P.StateM $ listToMaybe <$> T.readSTime False T.defaultTimeLocale "%b %d, %Y, %R"
