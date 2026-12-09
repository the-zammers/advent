module Common
    ( (:~>) (..)
    , Solution
    , runPipeline
    , pipelinedShow
    , typicalMain
    ) where

import Control.Arrow (Arrow (..), ArrowApply (..), ArrowChoice (..))
import Control.Category (Category (..))

import Parser qualified as P (Parser, parseMaybe)
import System.IO qualified as IO (putStrLn)

{- pipeline -}

infixr 1 :>>
data a :~> b where
    Arr :: (a -> b) -> a :~> b
    ParseArr :: P.Parser Maybe a -> String :~> a
    (:>>) :: (a :~> b) -> (b :~> c) -> a :~> c
    Fan :: (a :~> b) -> (a :~> c) -> a :~> (b, c)
    Split :: (a :~> b) -> (c :~> d) -> (a, c) :~> (b, d)

instance Category (:~>) where
    id = Arr id
    (.) = flip (:>>)
instance Arrow (:~>) where
    arr = Arr
    (***) = Split
    (&&&) = Fan

-- there are certainly more efficient instances of these! and I'm not not even bothering with ArrowLoop
instance ArrowChoice (:~>) where
    f +++ g = Arr $ (runPipeline f) +++ (runPipeline g)
    f ||| g = Arr $ (runPipeline f) ||| (runPipeline g)
instance ArrowApply (:~>) where
    app = Arr $ \(f, x) -> runPipeline f x

type Solution = String :~> (String, String)

runPipeline :: (i :~> o) -> (i -> o)
runPipeline (Arr f) = f
runPipeline (ParseArr f) = P.parseMaybe f
runPipeline (f :>> g) = runPipeline g . runPipeline f
runPipeline (Fan f g) = \x -> (runPipeline f x, runPipeline g x)
runPipeline (Split f g) = \(x, y) -> (runPipeline f x, runPipeline g y)

pipelinedShow :: (Show a, Show b) => (a, b) :~> (String, String)
pipelinedShow = Arr show *** Arr show

typicalMain :: Solution -> (String -> IO ())
typicalMain sol str = do
    let (outA, outB) = runPipeline sol str
    IO.putStrLn $ "part A: " ++ outA
    IO.putStrLn $ "part B: " ++ outB
