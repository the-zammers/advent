{-# LANGUAGE NoImplicitPrelude #-}

module Prelude
    ( module Types.Algebraic
    , module Types.NonAlgebraic
    , module Classes.Basic
    , module Classes.Numeric
    , module Classes.Semigroup
    , module Functors
    , module Folds
    , module Folds.Aliases
    , module Utils
    , module Equality
    , map
    )
where

{-
    present in standard Prelude but absent here:
    - ShowS, shows, showChar, showString, showParen
    - ReadS, reads, readParen, read, lex
    - errorWithoutStackTrace
    - asTypeOf, seq, ($!)
    - id and (.) provisionally replaced with Control.Category versions
    - all IO besides the type itself:
        - getChar, getLine, getContents, interact
        - putChar, putStr, putStrLn, print
        - IOError, ioError, userError
        - FilePath, readFile, writeFile, appendFile, readIO, readLn
    - a LOT of Data.List:
        - map (but replaced with a Functor version)
        - reverse
        - scanl, scanl1, scanr, scanr1
        - iterate, repeat, replicate, cycle
        - take, drop, takeWhile, dropWhile, span, break, splitAt
        - lookup
        - lines, words, unlines, unwords
        - zip, zip3, zipWith, zipWith3, unzip, unzip3
              (but now have MonadZip mzip, mzipWith, munzip)
        - head, tail, init last
              (first two replaced by Foldable1 versions)
        if I could reexport qualified modules, I would!
    - foldr1, foldr1', foldl1, foldl1' (replaced by Foldable1)
-}

{- FOURMOLU_DISABLE -}

{- BASIC -}

import Data.Bool as Types.Algebraic
    ( Bool (..), bool -- bool NEW
    , not, otherwise, (&&), (||)
    )

import Data.Maybe as Types.Algebraic
    ( Maybe (..), maybe
    , isJust, isNothing -- NEW
    , fromMaybe, listToMaybe, maybeToList -- NEW
    , catMaybes, mapMaybe -- NEW
    )

import Data.Either as Types.Algebraic
    ( Either (..), either
    , isLeft, isRight -- NEW
    , fromLeft, fromRight -- NEW
    , lefts, rights, partitionEithers -- NEW
    )

import Data.Ord as Types.Algebraic
    ( Ordering (..)
    , Down (..) -- NEW
    , comparing -- NEW
    )

import Data.Void as Types.Algebraic -- NEW
    ( Void, absurd
    )

import Data.Proxy as Types.Algebraic -- NEW
    ( Proxy (..)
    )

import Data.List as Types.Algebraic
    ( {- List, -} unfoldr
    , (++), filter
    , uncons, unsnoc -- NEW
    )
import Data.List.NonEmpty as Types.Algebraic -- NEW
    ( NonEmpty (..), nonEmpty
    )

{- NON-ALGEBRAIC DATATYPES
    some of which are actually algebraic (e.g. string, ratio, integer, IO)
-}

import Data.Char as Types.NonAlgebraic (Char)
import Data.String as Types.NonAlgebraic (String)

-- fixed?
import Data.Word as Types.NonAlgebraic (Word)
import Data.Int as Types.NonAlgebraic (Int)
import GHC.Float as Types.NonAlgebraic (Float, Double)
import Data.Ratio as Types.NonAlgebraic
    ( Ratio, Rational -- ratio NEW
    , (%), numerator, denominator -- NEW
    , approxRational -- NEW
    )
import GHC.Num as Types.NonAlgebraic (Integer, Natural)
import Positive as Types.NonAlgebraic (Positive) -- NEW

import System.IO as Types.NonAlgebraic (IO)

{- CLASSES -}

import Data.Eq as Classes.Basic
    ( Eq (..)
    )
import Data.Ord as Classes.Basic
    ( Ord (..)
    , clamp -- NEW
    )
import GHC.Enum as Classes.Basic
    ( Enum (..)
    , Bounded (..)
    )
import Utils as Classes.Basic (universe) -- NEW
import Data.Ix as Classes.Basic -- NEW
    ( Ix (..)
    )
import Text.Show as Classes.Basic
    ( Show (..)
    )
import Text.Read as Classes.Basic 
    ( Read (..)
    , readMaybe, readEither -- NEW
    )

import GHC.Num as Classes.Numeric
    ( Num (..)
    , subtract
    )
import GHC.Float as Classes.Numeric
    ( Floating (..)
    , RealFloat (..)
    )
import GHC.Real as Classes.Numeric
    ( Real (..)
    , Integral (..)
    , Fractional (..)
    , RealFrac (..)
    , fromIntegral, realToFrac
    , even, odd
    , (^), (^^), gcd, lcm
    )

import Data.Semigroup as Classes.Semigroup
    ( Semigroup (..)
    , cycle1 -- NEW
    )
import Data.Monoid as Classes.Semigroup
    ( Monoid (..)
    )

{- FUNCTORS -}

import Data.Functor as Functors
    ( Functor (..)
    , (<$>)
    , ($>), void -- NEW
    )
import Data.Functor.Identity as Functors -- NEW
    ( Identity (..) -- the only newtype wrapper reexported!
    )

import Control.Applicative as Functors
    ( Applicative (..)
    , Alternative (..) -- NEW
    , (<**>) -- NEW
    , liftA3, optional, asum -- NEW
    )
import Data.List.NonEmpty as Functors -- NEW
    ( some1
    )

import Control.Monad as Functors
    ( Monad (..)
    , MonadFail (..)
    , MonadPlus (..) -- NEW
    , (=<<), (>=>), (<=<) -- latter two NEW
    , forever -- NEW
    , join, mfilter, filterM -- NEW
    , mapAndUnzipM, zipWithM, zipWithM_ -- NEW
    , foldM, foldM_ -- NEW
    , replicateM, replicateM_ -- NEW -- maybe remove?
    , guard, when, unless -- NEW
    )
import Control.Monad.Zip as Functors
    ( mzip, mzipWith, munzip
    )

import Data.Bifunctor as Functors -- NEW
    ( Bifunctor (..)
    )

{- FOLDS -}

import Data.Foldable as Folds
    ( Foldable
        ( fold, foldMap, foldMap' -- fold NEW
        , foldr, foldr', foldl, foldl' -- foldl', foldr' NEW
        , toList, null, length, elem
        , sum, product
        -- , foldr1, foldl1
        -- , maximum, minimum
        )
    , foldrM, foldlM -- NEW

    , traverse_, sequenceA_, for_ -- ignored versions of traversable
    , asum -- NEW

    , concat, concatMap
    , and, or, any, all
    , notElem
    , find -- NEW
    )
import Data.Foldable as Folds.Aliases
    ( mapM_, sequence_, forM_ -- ignored versions of traversable
    , msum -- NEW
    )

import Data.Traversable as Folds
    ( Traversable (..), for -- for NEW
    , mapAccumL, mapAccumR -- NEW
    , forAccumM, mapAccumM -- NEW
    )
import Data.Traversable as Folds.Aliases
    ( forM -- NEW
    )

import Data.Bifoldable as Folds -- NEW
    ( Bifoldable (..)
    , bifoldr', bifoldl'
    , bifoldrM, bifoldlM

    -- , bifoldr1, bifoldl1 -- need a Bifoldable1 version instead
    , bitraverse_, bisequenceA_, bifor_ -- ignored versions of bitraversable
    )
import Data.Bifoldable as Folds.Aliases -- NEW
    ( bimapM_, bisequence_, biforM_ -- ignored versions of bitraversable
    )

import Data.Bitraversable as Folds -- NEW
    ( Bitraversable (..), bisequenceA, bifor
    {- , firstA, secondA -}
    , bimapAccumL, bimapAccumR
    )
import Data.Bitraversable as Folds.Aliases -- NEW
    ( bimapM, bisequence, biforM
    )

import Data.Foldable1 as Folds -- NEW
    ( Foldable1 (..)
    , foldr1, foldr1', foldl1, foldl1'
    , foldrM1, foldlM1, foldrMapM1, foldlMapM1
    , maximumBy, minimumBy
    )

import Data.Bifoldable1 as Folds -- NEW
    ( Bifoldable1 (..)
    )

{- UTILS -}

import Data.Function as Utils
    ( const, flip, ($)
    , (&), fix, on -- NEW
    )

-- not sure about this one
import Control.Category as Utils -- NEW-ish?
    ( id, (.)
    )

-- leave rest of Arrow, ArrowChoice: don't want to encourage (***) over bimap
import Control.Arrow as Utils -- NEW
    ( (&&&), (|||) 
    , (>>>), (<<<)
    )

import GHC.Err as Utils
    ( error, undefined
    )

import GHC.Stack as Utils -- NEW
    ( HasCallStack
    )

import Data.Kind as Utils -- NEW
    ( Type, Constraint
    )

import GHC.Base as Utils
    ( until
    , ($!)
    )

import Data.Tuple as Utils
    ( fst, snd
    , curry, uncurry
    , swap -- NEW
    )

{- EQUALITY
    though coerce and (:~:) are present, unsafeCoerce is NOT
-}

import Data.Type.Equality as Equality
    ( type (~)
    , (:~:) (..) -- NEW
    )
import Data.Coerce as Equality -- NEW
    ( Coercible, coerce
    )

{- FOURMOLU_ENABLE -}

{-
    as yet unincluded ideas from other alternative preludes:
    - prelude-level inclusion of text, bytestrings, containers, arrays
    - String/Text/Bystring conversions
    - error/die/panic on Text, polymorphic show
    - whenM, unlessM, ifM, guardM, andM(..), etc utils
    - either-maybe conversions
-}

map :: (Functors.Functor f) => (a -> b) -> f a -> f b
map = Functors.fmap
