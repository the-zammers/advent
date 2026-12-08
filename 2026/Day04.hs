module Day04 (day04) where

import Common
import Control.Applicative (Alternative (..), asum)
import Control.Monad (guard)
import Data.Coerce (coerce)
import Data.Foldable (foldlM)
import Data.Maybe (fromMaybe)
import ListUtils (chunksOfNonEmpty')
import Numeric.Natural (Natural)
import Positive (Positive, lengthNonEmpty)

import Data.List.NonEmpty qualified as NE
import Parser qualified as P
import State qualified as P

{-
    Cute but could be more efficient (though laziness is helping a bunch): O(n^2)
        1) Create a collection of possibilities from [1 .. length]
        2) For all n: if length-n fragments do not all match, remove n
        3) Return lowest remaining n (guaranteed to have the trivial fragment at least)
    Might be more efficient? Benefits less from laziness, I think, and also O(n^2)
        1) Create a collection of possibilities from [1 .. length]
        2) For all j,k: if col_j !~ col_k, remove abs(j-k) and anything of which it's a multiple
        3) Return lowest remaining n (guaranteed to have length left at least)
-}

{- useful types -}

data Color = Red | Orange | Yellow | Green | Blue | Violet
    deriving (Eq)

colorParser :: P.Parser Maybe Color
colorParser = P.dictNoBacktrack assocs P.item
  where
    assocs = [('r', Red), ('o', Orange), ('y', Yellow), ('g', Green), ('b', Blue), ('v', Violet)]

newtype OrWild a = OrWild (Maybe a)

matches :: (Eq a) => OrWild a -> OrWild a -> Bool
matches (OrWild x) (OrWild y) = fromMaybe True $ liftA2 (==) x y

-- uses Maybe's Alternative instance, so short-circuits left-to-right
unify :: (Eq a) => OrWild a -> OrWild a -> Maybe (OrWild a)
unify x y = unifyUnsafe x y <$ guard (matches x y)
  where
    unifyUnsafe :: forall a. OrWild a -> OrWild a -> OrWild a
    unifyUnsafe = coerce $ (<|>) @Maybe @a -- given that they don't conflict

wildcard :: OrWild a
wildcard = OrWild Nothing

{- actual solution -}

type Barcode = [OrWild Color]
type BarcodeFragment = NE.NonEmpty (OrWild Color)

day04' :: Solution
day04' = Fan (fst partA) (fst partB) >>> Split (snd partA) (snd partB) >>> pipelinedShow
  where
    partA :: (String :~> [Barcode], [Barcode] :~> Natural)
    partA = (ParseArr (eachLine parser), Arr (sum . map solve))
    partB :: (String :~> Barcode, Barcode :~> Natural)
    partB = (ParseArr (asOneLine parser), Arr solve)

day04 :: String -> IO ()
day04 = typicalMain day04'

parser :: P.Parser Maybe Barcode
parser = P.many $ (wildcard <$ P.char '?') P.<|> (OrWild . Just <$> colorParser)

eachLine :: P.Parser Maybe a -> P.Parser Maybe [a]
eachLine p = P.endBy p (P.char '\n')
asOneLine :: P.Parser Maybe a -> P.Parser Maybe a
asOneLine p = P.update (filter (/= '\n')) *> p

-- we don't see zero-length barcodes in the input, but it makes the types easier
solve :: Barcode -> Natural
solve xs = case NE.nonEmpty xs of
    Nothing -> 0
    Just barcode ->
        (fromIntegral . lengthNonEmpty)
            $ (fromMaybe barcode . asum) -- fallback to trivial if none shorter succeed
            $ [ verticalUnify $ chunksOfNonEmpty' n barcode
              | n <- nonTrivialChunkLengths barcode
              ]
  where
    verticalUnify :: NE.NonEmpty BarcodeFragment -> Maybe BarcodeFragment
    verticalUnify = mapVia sequenceA (foldlM unify wildcard) NE.transpose
    nonTrivialChunkLengths :: NE.NonEmpty a -> [Positive]
    nonTrivialChunkLengths = NE.init . NE.zipWith const (NE.fromList [1 ..])

{-
    looser than actual `sequenceA . fmap fun . distribute`, but has kind of the same shape. ish.

               G fun
           G F ─────→ G H
 distribute ↑          ↓ sequence
           F G ╌╌╌╌╌→ H G
-}

mapVia
    :: (Functor g)
    => (forall b. g (h b) -> h (g b)) -- sequence
    -> (f a -> h a)
    -> (forall b. f (g b) -> g (f b)) -- distribute
    -> (f (g a) -> h (g a))
mapVia back fun there = back . fmap fun . there
