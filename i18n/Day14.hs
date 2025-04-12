module Day14 (day14) where

import Data.Ratio (denominator, numerator)
import qualified Parser as P

data TradUnit = Mo | Rin | Bu | Sun | Shaku | Ken | Jo | Cho | Ri
    deriving (Eq, Show)

tradUnitToMeters :: TradUnit -> Rational
tradUnitToMeters x = shakuFraction x * 10 / 33
  where
    shakuFraction = \case
        Mo -> 1 / 10_000
        Rin -> 1 / 1_000
        Bu -> 1 / 100
        Sun -> 1 / 10
        Shaku -> 1
        Ken -> 6
        Jo -> 10
        Cho -> 360
        Ri -> 12960

day14 :: String -> IO ()
day14 = print . sum . map (uncurry findArea) . P.parseMaybe parser

parser :: P.Parser Maybe [((Integer, TradUnit), (Integer, TradUnit))]
parser = P.sepEndBy [(a, b) | a <- measure, _ <- P.string " × ", b <- measure] (P.char '\n')
  where
    measure = (,) <$> jnum <*> junit
    junit = P.dictWith P.char [('毛', Mo), ('厘', Rin), ('分', Bu), ('寸', Sun), ('尺', Shaku), ('間', Ken), ('丈', Jo), ('町', Cho), ('里', Ri)]

jnum :: P.Parser Maybe Integer
jnum = [sum a + b | a <- P.many grouping, b <- lastgroup]
  where
    grouping = [(sum mantissa + lastmantissa) * mult | mantissa <- P.many digit, lastmantissa <- lastdigit, mult <- myriad]
    lastgroup = [sum mantissa + lastmantissa | mantissa <- P.many digit, lastmantissa <- lastdigit]
    digit = [x * size | x <- P.option 1 jdigit, size <- power]
    lastdigit = [x | x <- P.option 0 jdigit]
    jdigit = P.dictWith P.char $ zip "一二三四五六七八九" [1 .. 9]
    power = P.dictWith P.char [('十', 10), ('百', 100), ('千', 1_000)]
    myriad = P.dictWith P.char [('万', 10_000), ('億', 100_000_000)]

findArea :: (Integer, TradUnit) -> (Integer, TradUnit) -> Integer
findArea a b = deratio $ toMeters a * toMeters b
  where
    toMeters (val, unit) = fromInteger val * tradUnitToMeters unit
    deratio x = if denominator x == 1 then numerator x else error "nonintegral"
