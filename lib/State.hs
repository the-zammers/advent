-- for runSM specifically
{-# LANGUAGE FieldSelectors #-}

module State
    ( StateM (StateM, runSM)
    , State
    , module Data.Functor.Identity
    , runState
    , StateMonad (update, set, fetch)
    ) where

import Control.Applicative
import Control.Monad (MonadPlus)
import Data.Functor.Identity (Identity (..))

newtype StateM m s a = StateM {runSM :: s -> m (a, s)}

type State = StateM Identity

runState :: State s a -> (s -> (a, s))
runState s = runIdentity . runSM s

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

instance (Alternative m, Monad m) => Alternative (StateM m s) where
    empty = StateM $ \_ -> empty
    StateM m <|> StateM n = StateM $ \s -> m s <|> n s

instance (Alternative m, Monad m) => MonadPlus (StateM m s)

instance (Monad m) => StateMonad (StateM m s) s where
    update f = StateM $ \s -> pure (s, f s)

{-
instance (Alternative m, Monad m, MonadFail m) => IsString (StateM m String String) where
    fromString "" = pure ""
    fromString (x : xs) = do
        (x' : _) <- update @(StateM m String) (drop 1)
        guard $ x == x'
        _ <- fromString @(StateM m String String) xs
        pure $ x : xs
        -}
