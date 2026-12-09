module Day08 (day08) where

import Common
import Data.List (genericIndex, genericLength, genericTake)
import Numeric.Natural (minusNaturalMaybe)
import Positive (positivePlusNatural, weakPred)
import Utils (isqrt, untilFailure)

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
    | seed <- P.string "Seed: " *> many P.lower <* P.char '\n'
    , start <- P.string "Password start: " *> P.nat <* P.char '\n'
    , len <- P.string "Password length: " *> P.nat <* P.char '\n'
    ]

incrementStart :: Natural -> SeedWithParameters -> SeedWithParameters
incrementStart n params = params {start = positivePlusNatural params.start n}

generatePassword :: SeedWithParameters -> Password
generatePassword params =
    let indices = genericTake params.length [weakPred params.start ..]
        refineIndex' = refineIndex (genericLength params.seed)
     in gather params.seed $ fmap refineIndex' $ indices
  where
    gather :: (Integral i) => [a] -> [i] -> [a]
    gather xs = fmap (genericIndex xs)

-- only recursive function
refineIndex :: Natural -> (Natural -> Natural)
refineIndex len = untilFailure $ \n -> do
    n' <- minusNaturalMaybe n len
    let (k, tri) = previousTriangularNumber n'
    pure $ 2 * k - (n' - tri)

{-
    index: largest k such that k(k+1)/2 <= n
       -> k^2 + k - 2n <= 0
       -> k <= (sqrt(8n+1)-1) / 2
       -> k = floor( (sqrt(8n+1)-1) / 2 )
-}
previousTriangularNumber :: Natural -> (Natural, Natural)
previousTriangularNumber n =
    let k = (isqrt (8 * n + 1) - 1) `div` 2
     in (k, k * (k + 1) `div` 2)
