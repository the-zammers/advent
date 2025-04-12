module Day10 (day10) where

import qualified Crypto.BCrypt as C
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.ICU as TI
import qualified Parser as P

type Entries = M.Map String (Either T.Text BS.ByteString)

day10 :: String -> IO ()
day10 = print . uncurry valids . maybe (error "no parse") fst . P.parse parser

parser :: P.Parser Maybe (Entries, [(String, T.Text)])
parser = [(M.fromList hashes, attempts) | hashes <- P.endBy (line $ Right . BSC.pack) newline, _ <- newline, attempts <- P.sepBy (line T.pack) newline]
  where
    line f = [(name, f hash) | name <- P.word, _ <- P.char ' ', hash <- P.some (P.sat (/= '\n'))]
    newline = P.char '\n'

valids :: Entries -> [(String, T.Text)] -> Integer
valids _ [] = 0
valids dict ((name, attempt) : xs) =
    case dict M.! name of
        Left password ->
            if (TI.compareUnicode [] password attempt == EQ)
                then 1 + valids dict xs
                else valids dict xs
        Right hash ->
            if any (C.validatePassword hash . T.encodeUtf8) $ variations $ TI.nfc attempt
                then 1 + valids (M.insert name (Left attempt) dict) xs
                else valids dict xs

variations :: T.Text -> [T.Text]
variations t =
    case T.uncons t of
        Nothing -> [T.empty]
        Just (h, rest) ->
            if h' == h''
                then map (T.cons h) rest'
                else map (T.cons h) rest' ++ map (T.append h'') rest'
          where
            h' = T.singleton h
            h'' = TI.nfd h'
            rest' = variations rest
