module Day05
    ( day05
    ) where

import Common
import Control.Monad (guard)
import Data.Bifunctor (Bifunctor (..))
import Data.Coerce (coerce)
import Data.Tuple (swap)
import Numeric.Natural (Natural)
import Utils (nTimes, untilFailure)

import qualified Data.Set as S
import qualified Parser as P

{- data types and parsers -}

data Button
    = Append Natural
    | Multiply Natural
    | Divide Natural
    | Replace Natural Natural
    | Octal
    | Backspace

buttonParser :: P.Parser Maybe Button
buttonParser = P.between (P.char '[') (P.char ']') $ P.asum buttons
  where
    buttons =
        [ [Replace a b | a <- P.nat, _ <- P.string "->", b <- P.nat]
        , Append <$> P.nat
        , Multiply <$> (P.char '*' *> P.nat)
        , Divide <$> (P.char '/' *> P.nat)
        , Octal <$ P.string "oct"
        , Backspace <$ P.string "bksp"
        ]

{- core components of solution -}

day05' :: Solution [Button] Natural [Button] Natural
day05' =
    Solution
        { parserA = parser
        , parserB = parser
        , solverA = sum . solve partA
        , solverB = sum . solve partB
        }

day05 :: String -> IO ()
day05 contents = do
    print $ day05'.solverA $ P.parseMaybe day05'.parserA contents
    print $ day05'.solverB $ P.parseMaybe day05'.parserB contents

parser :: P.Parser Maybe [Button]
parser = P.sepBy buttonParser P.whitespace <* P.char '\n'

-- NOT the Semigroup wrapper
type Endo a = a -> a

solve
    :: ([Button] -> Endo (S.Set Natural, S.Set Natural))
    -> ([Button] -> S.Set Natural)
solve part buttons = fst $ part buttons (S.empty, S.singleton 0)

partA :: [Button] -> Endo (S.Set Natural, S.Set Natural)
partA buttons = nTimes 3 $ \(seen, frontier) ->
    let exercise button = S.map (press button) frontier
        frontier' = foldMap exercise buttons
     in ( S.union frontier' seen
        , S.difference frontier' seen
        )

partB :: [Button] -> Endo (S.Set Natural, S.Set Natural)
partB buttons = untilFailure $ \(seen, frontier) ->
    let exercise button = S.mapMaybe (protect4 . press button) frontier
        frontier' = foldMap exercise buttons
     in ( S.union frontier' seen
        , S.difference frontier' seen
        )
            <$ guard (not $ S.null frontier)
  where
    protect4 :: Natural -> Maybe Natural
    protect4 n = n <$ guard (n <= 9999)

{- rest of machinery -}

press :: Button -> (Natural -> Natural)
press (Append a) = \n -> 10 * n + a
press Backspace = (`div` 10)
press (Multiply a) = (* a)
press (Divide a) = (`div` a)
press Octal = refoldWithMap (fromDigits 10) id (toDigits 8)
press (Replace a b) = \case
    0 -> replace (a, b) 0 -- special case
    n -> refoldWithMap (fromDigits 10) (replace (a, b)) (toDigits 10) $ n

replace :: (Eq a) => (a, a) -> (a -> a)
replace (from, to) x
    | from == x = to
    | otherwise = x

-- transform between a natural and its digits base b in *reverse* order
-- both treat 0 as having 0 digits
-- toDigits is unfoldr-compatible, but fromDigits doesn't quite match foldr
toDigits :: Natural -> (Natural -> Maybe (Natural, Natural))
toDigits _ 0 = Nothing
toDigits b n = Just (swap $ divMod n b)
fromDigits :: Natural -> (Maybe (Natural, Natural) -> Natural)
fromDigits _ Nothing = 0
fromDigits b (Just (x, y)) = b * y + x

-- unfoldr/foldr-looking version of more general refoldWithMap'
refoldWithMap
    :: forall a b c d
     . (Maybe (c, d) -> d)
    -> (b -> c)
    -> (a -> Maybe (b, a))
    -> (a -> d)
refoldWithMap = coerce $ refoldWithMap' @ListF @a @b @c @d

{- abstract helpers -}

-- the base functor for [a] is isomorphic to Maybe ((,) a)
newtype ListF a b = ListF (Maybe (a, b))
instance Functor (ListF a) where
    fmap f = coerce $ fmap @Maybe (fmap @((,) a) f)
instance Bifunctor ListF where
    bimap f g = coerce $ fmap @Maybe (bimap @(,) f g)

-- like a normal hylomorphism but with an extra map
refoldWithMap'
    :: forall f a b c d
     . (Bifunctor f)
    => (f c d -> d)
    -> (b -> c)
    -> (a -> f b a)
    -> (a -> d)
refoldWithMap' cata inner ana = go where go = cata . bimap inner go . ana
