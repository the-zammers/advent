module Common
    ( Solution (..)
    , SameTypes
    ) where

import qualified Parser as P

data Solution inA outA inB outB
    = Solution
    { parserA :: P.Parser Maybe inA
    , solverA :: inA -> outA
    , parserB :: P.Parser Maybe inB
    , solverB :: inB -> outB
    }

type SameTypes input output = Solution input output input output
