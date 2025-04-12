module Day01 (day01) where

import qualified Data.ByteString.Lazy as BS
import qualified Data.Text.Lazy as T
import qualified Data.Text.Lazy.Encoding as T

day01 :: BS.ByteString -> IO ()
day01 = print . sum . map getCost . BS.split (fromIntegral $ fromEnum '\n')

getCost :: BS.ByteString -> Int
getCost message = case (bytes <= 160, chars <= 140) of
    (True, True) -> 13
    (True, False) -> 11
    (False, True) -> 7
    (False, False) -> 0
  where
    bytes = BS.length message
    chars = T.length . T.decodeUtf8 $ message
