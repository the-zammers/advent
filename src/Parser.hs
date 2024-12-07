{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MonadComprehensions #-}
{-# LANGUAGE MultiParamTypeClasses #-}

{- FOURMOLU_DISABLE -}
module Parser 
    ( Parser, parse
    , StateM (runSM)
    , StateMonad (update, set, fetch)
    , item
    , first
    , chainl, chainr, chainl1, chainr1
    , sat, char, string
    , digit, lower, upper, letter, alphanum, word
    , ident, nat, int
    ) where
{- FOURMOLU_ENABLE -}

import Control.Applicative (Alternative)
import Control.Monad (MonadPlus)
import Control.Monad.Combinators
import Data.Char (digitToInt, isAlphaNum, isDigit, isLetter, isLowerCase, isUpperCase)

type Parser m = StateM m String
type LegalParser a = (Alternative a, Monad a, MonadFail a)

parse :: Parser m a -> (String -> m (a, String))
parse = runSM

item :: (LegalParser m) => Parser m Char
item = [x | (x : _) <- update (drop 1)]

first :: Parser [] a -> Parser [] a
first p = StateM $ \inp -> case (runSM p) inp of
    [] -> []
    (x : _) -> [x]

chainl, chainr :: (LegalParser m) => Parser m a -> Parser m (a -> a -> a) -> a -> Parser m a
chainl1, chainr1 :: (LegalParser m) => Parser m a -> Parser m (a -> a -> a) -> Parser m a
chainl p op v = option v (p `chainl1` op)
chainr p op v = option v (p `chainr1` op)
chainl1 p op = p >>= rest
  where
    rest acc = option acc $ do f <- op; y <- p; rest (f acc y)
chainr1 p op = do x <- p; option x [f x acc | f <- op, acc <- chainr1 p op]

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

word :: (LegalParser m) => Parser m String
word = many letter

ident :: (LegalParser m) => Parser m String
ident = [x : xs | x <- lower, xs <- many alphanum]

nat, int :: (LegalParser m) => Parser m Int
nat = (digitToInt <$> digit) `chainl1` pure (\m n -> 10 * m + n)
int = [f n | f <- op, n <- nat]
  where
    op = option id [negate | _ <- char '-']

-- typeclasses

newtype StateM m s a = StateM {runSM :: s -> m (a, s)}

class (Monad m) => StateMonad m s where
    update :: (s -> s) -> m s
    set :: s -> m s
    fetch :: m s

    set s = update (const s)
    fetch = update id

instance (Functor m) => Functor (StateM m s) where
    fmap f m = StateM $ fmap (\(a, s) -> (f a, s)) . runSM m

instance (Monad m) => Applicative (StateM m s) where
    pure v = StateM $ \s -> pure (v, s)
    mf <*> mx = StateM $ \s -> do
        (f, s') <- runSM mf s
        (x, s'') <- runSM mx s'
        pure (f x, s'')
    m *> k = m >>= \_ -> k

instance (Monad m) => Monad (StateM m s) where
    stm >>= f = StateM $ \s -> do
        (v, s') <- runSM stm s
        runSM (f v) s'

instance (MonadFail m) => MonadFail (StateM m s) where
    fail str = StateM $ \_ -> fail str

instance (Monad m, Alternative m) => Alternative (StateM m s) where
    empty = StateM $ \_ -> empty
    StateM m <|> StateM n = StateM $ \s -> m s <|> n s

instance (Monad m, Alternative m) => MonadPlus (StateM m s)

instance (Monad m) => StateMonad (StateM m s) s where
    update f = StateM $ \s -> pure (s, f s)
