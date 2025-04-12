module Day13 (day13) where

import Control.Applicative (asum)
import Control.Exception (evaluate, try)
import qualified Data.ByteString as BS
import Data.Char (digitToInt, isHexDigit, isLetter)
import Data.List (findIndex)
import Data.Maybe (fromJust)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.Encoding.Error as T
import qualified Parser as P

data Clue = Clue {len :: Int, hint :: (Int, Char)} deriving (Show)

day13 :: String -> IO ()
day13 input = do
    let (dict, clues) = maybe (error "no parse") fst . P.parse parser $ input
    dict' <- mapM decode dict
    print $ sum $ map (fromJust . makeSolver dict') clues

parser :: P.Parser Maybe ([BS.ByteString], [Clue])
parser =
    [ (dict, clues)
    | dict <- P.endBy (BS.pack <$> P.some byte) newline
    , _ <- newline
    , clues <- P.endBy clueLine newline
    ]
  where
    byte = hexToWord8 <$> P.sat isHexDigit <*> P.sat isHexDigit
    clueLine = [Clue (a + 1 + b) (a, c) | _ <- P.many (P.char ' '), a <- length <$> P.many (P.char '.'), c <- P.letter, b <- length <$> P.many (P.char '.')]
    newline = P.char '\n'
    hexToWord8 a b = fromIntegral $ digitToInt a * 16 + digitToInt b

decode :: BS.ByteString -> IO T.Text
decode bs = do
    let withbom
            | BS.take 3 bs == BS.pack [239, 187, 191] =
                checkParse $ T.decodeUtf8With ld $ BS.drop 3 bs
            | BS.take 2 bs == BS.pack [255, 254] =
                checkParse $ T.decodeUtf16LEWith ld $ BS.drop 2 bs
            | BS.take 2 bs == BS.pack [254, 255] =
                checkParse $ T.decodeUtf16BEWith ld $ BS.drop 2 bs
            | otherwise = Nothing
    withoutbom <-
        mapM
            (\f -> fmap (checkParse =<<) $ exceptionToMaybe $ f bs)
            [ T.decodeLatin1
            , T.decodeUtf8With ld
            , T.decodeUtf16LEWith ld
            , T.decodeUtf16BEWith ld
            ]
    pure $ fromJust $ asum $ withbom : withoutbom
  where
    exceptionToMaybe x = either (const Nothing) Just <$> try @T.UnicodeException (evaluate x)
    checkParse = guarded (T.all (\x -> isLetter x && x < '\x4e00'))
    guarded p a = if p a then Just a else Nothing
    ld = T.strictDecode

makeSolver :: [T.Text] -> (Clue -> Maybe Int)
makeSolver dict clue = succ <$> findIndex fits dict
  where
    fits word = T.length word == len clue && uncurry ((==) . T.index word) (hint clue)
