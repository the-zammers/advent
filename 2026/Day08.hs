module Day08 (day08) where

import Common
import Numeric.Natural (Natural, minusNaturalMaybe)
import Positive (Positive, positivePlusNatural, weakPred)
import Utils (isqrt, untilFailure)

import Data.List qualified as L
import Parser qualified as P

data SeedWithParameters = SeedWithParameters
    { seed :: String
    , start :: Positive
    , length :: Natural
    }
type Password = String

day08' :: Solution
day08' = ParseArr parser >>> main >>> Split (Arr id) (Arr id)
  where
    main :: SeedWithParameters :~> (Password, Password)
    main =
        Fan (Arr id) (Arr $ incrementStart 100_000_000_000_000)
            >>> Split (Arr generatePassword) (Arr generatePassword)

day08 :: String -> IO ()
day08 contents = typicalMain day08' contents

parser :: P.Parser Maybe SeedWithParameters
parser =
    [ SeedWithParameters {seed = seed, start = start, length = len}
    | seed <- P.string "Seed: " *> P.many P.lower <* P.char '\n'
    , start <- P.string "Password start: " *> P.nat <* P.char '\n'
    , len <- P.string "Password length: " *> P.nat <* P.char '\n'
    ]

incrementStart :: Natural -> SeedWithParameters -> SeedWithParameters
incrementStart n params = params {start = positivePlusNatural params.start n}

generatePassword :: SeedWithParameters -> Password
generatePassword params =
    let indices = L.genericTake params.length [weakPred params.start ..]
        refineIndex' = refineIndex (L.genericLength params.seed)
     in gather params.seed $ fmap refineIndex' $ indices
  where
    gather :: (Integral i) => [a] -> [i] -> [a]
    gather xs = fmap (L.genericIndex xs)

-- only recursive function
refineIndex :: Natural -> (Natural -> Natural)
refineIndex len = untilFailure $ \n -> do
    n' <- minusNaturalMaybe n len
    let (index, tri) = previousTriangularNumber n'
    pure $ 2 * index - (n' - tri)

{-
    index: largest k such that k(k+1)/2 <= n
       -> k^2 + k - 2n <= 0
       -> k <= (sqrt(8n+1)-1) / 2
       -> k = floor( (sqrt(8n+1)-1) / 2 )
-}
previousTriangularNumber :: Natural -> (Natural, Natural)
previousTriangularNumber n =
    let index = (isqrt (8 * n + 1) - 1) `div` 2
     in (index, index * (index + 1) `div` 2)
