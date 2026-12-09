{- FOURMOLU_DISABLE -}
module Parser 
    ( Parser, parse, parseMaybe, removeBacktracking, item, complete, eof
    , Alternative ((<|>)), asum, empty, many, optional, some, some1
    , between, option
    , manyTill, someTill, skipManyTill, skipSomeTill
    , endBy, endBy1, sepBy, sepBy1, sepEndBy, sepEndBy1
    , chainl, chainr, chainl1, chainr1
    , replicateM, replicateM_
    , dict, dictWith, dictNoBacktrack
    , sat, char, string
    , digit, lower, upper, letter, alphanum, whitespace
    , word, ident, typeIdent
    , nat, int
    , haskellLexeme
    , eachLine, asOneLine, indexedGrid
    ) where
{- FOURMOLU_ENABLE -}

import Control.Applicative (Alternative ((<|>)), asum, empty, many, optional, some)
import Control.Monad (replicateM, replicateM_)
import Data.Char (digitToInt, isAlphaNum, isDigit, isLetter, isLowerCase, isSpace, isUpperCase)
import Data.List.NonEmpty (some1)
import Data.Maybe (listToMaybe)
import GHC.Stack (HasCallStack)
import ListUtils (index2With)
import State

import Text.ParserCombinators.ReadP qualified as ReadP
import Text.Read.Lex qualified as ReadP

-- core

type Parser m = StateM m String
type LegalParser a = (Alternative a, Monad a, MonadFail a)

parse :: Parser m a -> (String -> m (a, String))
parse = runSM

parseMaybe :: (HasCallStack) => Parser Maybe a -> (String -> a)
parseMaybe parser input = case runSM parser input of
    Nothing -> error "parseMaybe : no parse"
    Just (x, "") -> x
    Just (_, y) -> error $ "parseMaybe : incomplete parse, \"" ++ y' ++ "\" remaining"
      where
        y' = case splitAt 20 y of (y'', "") -> y''; (y'', _) -> y'' ++ "..."

removeBacktracking :: Parser [] a -> Parser Maybe a
removeBacktracking (StateM f) = StateM (listToMaybe . f)

item :: (LegalParser m) => Parser m Char
item = [x | (x : _) <- update (drop 1)]

-- eats entirety of line without backtracking, so complete *> item always fails
complete :: (LegalParser m) => Parser m String
complete = set ""

eof :: (LegalParser m) => Parser m ()
eof = [() | "" <- fetch]

-- combinators

between :: (Applicative m) => m open -> m close -> m a -> m a
between open close x = open *> x <* close

endBy, endBy1, sepBy, sepBy1, sepEndBy, sepEndBy1 :: (Alternative m) => m a -> m sep -> m [a]
endBy x sep = many (x <* sep)
endBy1 x sep = some (x <* sep)
sepBy x sep = sepBy1 x sep <|> pure []
sepBy1 x sep = liftA2 (:) x (many (sep *> x))
sepEndBy x sep = sepEndBy1 x sep <|> pure []
sepEndBy1 x sep = liftA2 (:) x ((sep *> sepEndBy x sep) <|> pure [])

manyTill, someTill :: (Alternative m) => m a -> m end -> m [a]
manyTill x end = ([] <$ end) <|> liftA2 (:) x (manyTill x end)
someTill x end = liftA2 (:) x (manyTill x end)

skipManyTill, skipSomeTill :: (Alternative m) => m a -> m end -> m end
skipManyTill x end = end <|> (x *> (skipManyTill x end))
skipSomeTill x end = x *> skipManyTill x end

option :: (Alternative m) => a -> m a -> m a
option fallback x = x <|> pure fallback

dict :: (Alternative m) => [(m a, b)] -> m b
dict = asum . map (\(c, v) -> v <$ c)

dictWith :: (Alternative m) => (a -> m c) -> [(a, b)] -> m b
dictWith f = asum . map (\(c, v) -> v <$ f c)

dictNoBacktrack :: (Alternative m, Eq a, Monad m) => [(a, b)] -> (m a -> m b)
dictNoBacktrack assocs f = (\x -> liftMaybe $ lookup x assocs) =<< f
  where
    liftMaybe = maybe empty pure

chainl, chainr :: (LegalParser m) => Parser m a -> Parser m (a -> a -> a) -> a -> Parser m a
chainl1, chainr1 :: (LegalParser m) => Parser m a -> Parser m (a -> a -> a) -> Parser m a
chainl p op v = option v (p `chainl1` op)
chainr p op v = option v (p `chainr1` op)
chainl1 p op = p >>= rest
  where
    rest acc = option acc $ do f <- op; y <- p; rest (f acc y)
chainr1 p op = do x <- p; option x [f x acc | f <- op, acc <- chainr1 p op]

-- basics

sat :: (LegalParser m) => (Char -> Bool) -> Parser m Char
sat p = [x | x <- item, p x]

char :: (LegalParser m) => Char -> Parser m Char
char x = sat (== x)

string :: (LegalParser m) => String -> Parser m String
string "" = pure ""
string (x : xs) = [x : xs | _ <- char x, _ <- string xs]

digit, lower, upper :: (LegalParser m) => Parser m Char
digit = sat isDigit
lower = sat isLowerCase
upper = sat isUpperCase

letter, alphanum :: (LegalParser m) => Parser m Char
letter = sat isLetter
alphanum = sat isAlphaNum

whitespace :: (LegalParser m) => Parser m Char
whitespace = sat isSpace

word :: (LegalParser m) => Parser m String
word = some letter

ident :: (LegalParser m) => Parser m String
ident = [x : xs | x <- lower, xs <- many alphanum]

typeIdent :: (LegalParser m) => Parser m String
typeIdent = [x : xs | x <- upper, xs <- many alphanum]

nat, int :: (Integral i, LegalParser m) => Parser m i
nat = fmap fromIntegral $ (digitToInt <$> digit) `chainl1` pure (\m n -> 10 * m + n)
int = [f n | f <- op, n <- nat]
  where
    op = option id [negate | _ <- char '-']

-- would be NonEmpty if NonEmpty were a monad
haskellLexeme :: Parser [] String
haskellLexeme = show <$> parser
  where
    lex' :: String -> [(ReadP.Lexeme, String)]
    lex' = ReadP.readP_to_S ReadP.lex
    parser = StateM $ \s -> case lex' s of
        [(ReadP.EOF, _)] -> empty
        [] -> empty
        (x : xs) -> (x : xs)

eachLine :: (LegalParser m) => Parser m a -> Parser m [a]
eachLine p = endBy p (char '\n')

asOneLine :: (LegalParser m) => Parser m a -> Parser m a
asOneLine p = update (filter (/= '\n')) >> p

indexedGrid :: (Integral i, LegalParser m) => (i -> i -> b) -> Parser m a -> Parser m [(b, a)]
indexedGrid f p = index2With f <$> eachLine (many p)
