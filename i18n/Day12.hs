module Day12 (day12) where

import Data.Char (isLetter, isUpper)
import Data.Function (on)
import Data.List (sortBy)
import Data.Ord (comparing)
import qualified Data.Text as T
import qualified Data.Text.ICU as TI
import qualified Parser as P

data Person = Person {getName :: T.Text, getNumber :: Integer} deriving (Eq, Show)

newtype SwedishC = SwedishC Char deriving (Eq, Show)

instance Ord SwedishC where
    compare (SwedishC a) (SwedishC b) = comparing inSwedishAlphabet a b
      where
        inSwedishAlphabet 'å' = 26
        inSwedishAlphabet 'ä' = 27
        inSwedishAlphabet 'ö' = 28
        inSwedishAlphabet x = fromEnum x - fromEnum 'a'

day12 :: String -> IO ()
day12 input = print $ product $ map getMiddleWith [englishCompare, swedishCompare, dutchCompare]
  where
    book = maybe (error "no parse") fst . P.parse parser $ input
    getMiddleWith comp = (.getNumber) $ (sortBy (comp `on` (.getName)) book) !! (length book `div` 2)

parser :: P.Parser Maybe [Person]
parser = P.sepBy line (P.char '\n')
  where
    line = [Person (T.pack lastName) number | lastName <- P.manyTill P.item (P.string ", "), _firstName <- P.manyTill P.item (P.string ": "), number <- P.nat]

englishCompare :: T.Text -> T.Text -> Ordering
englishCompare = comparing (T.filter isLetter . T.concatMap substitute . TI.nfd . T.toLower)
  where
    substitute 'æ' = T.pack "ae"
    substitute 'ı' = T.singleton 'i'
    substitute 'ø' = T.singleton 'o'
    substitute x = T.singleton x

swedishCompare :: T.Text -> T.Text -> Ordering
swedishCompare = comparing (map SwedishC . T.unpack . T.filter isLetter . T.concatMap substitute . T.toLower)
  where
    substitute 'å' = T.singleton 'å'
    substitute 'ä' = T.singleton 'ä'
    substitute 'ö' = T.singleton 'ö'
    substitute 'æ' = T.singleton 'ä'
    substitute 'ı' = T.singleton 'i'
    substitute 'ø' = T.singleton 'ö'
    substitute x = TI.nfd $ T.singleton x

dutchCompare :: T.Text -> T.Text -> Ordering
dutchCompare a b = englishCompare (T.dropWhile (not . isUpper) a) (T.dropWhile (not . isUpper) b)
