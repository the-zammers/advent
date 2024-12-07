module Day03 (day03) where

import qualified Control.Monad.Combinators as P
import Parser (Parser)
import qualified Parser as P

day03 :: Maybe String -> IO ()
day03 Nothing = error "input required"
day03 (Just contents) = do
    print $ sum $ map (uncurry (*)) $ parse partA contents
    print $ sum $ map (uncurry (*)) $ parse partB contents

parse :: Parser Maybe a -> (String -> a)
parse p = maybe (error "no parse") fst . P.parse p

mulParser :: Parser Maybe (Int, Int)
mulParser = P.string "mul" *> P.between (P.char '(') (P.char ')') [(x, y) | x <- P.nat, _ <- P.char ',', y <- P.nat]

partA, partB :: Parser Maybe [(Int, Int)]
partA = P.many $ P.skipManyTill P.item mulParser
partB = enabled
  where
    enabled = P.option [] $ P.skipManyTill P.item $ (P.string "don't()" *> disabled) P.<|> ((:) <$> mulParser <*> enabled)
    disabled = P.option [] $ P.skipManyTill P.item (P.string "do()" *> enabled)
