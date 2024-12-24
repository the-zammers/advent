module Day24 (day24) where

import Data.Char
import Data.List
import qualified Data.Map as M
import Data.Maybe
import qualified Parser as P

data GateType = And | Or | Xor
    deriving (Eq, Show)
data Gate = Gate GateType String String String
    deriving (Eq, Show)

day24 :: String -> IO ()
day24 contents = do
    let (inputs, gates) = maybe (error "no parse") fst $ P.parse parser contents
    print $ getVal $ evaluate gates inputs
    print $ getString $ findIllegal gates

parser :: P.Parser Maybe (M.Map String Integer, [Gate])
parser = [(M.fromList is, gs) | is <- P.sepBy input (P.char '\n'), _ <- P.string "\n\n", gs <- P.sepBy gate (P.char '\n')]
  where
    input = [(x, fromIntegral $ digitToInt val) | x <- name, _ <- P.string ": ", val <- P.char '0' P.<|> P.char '1']
    gate = [Gate which a b c | a <- name, _ <- P.char ' ', which <- gateType, _ <- P.char ' ', b <- name, _ <- P.string " -> ", c <- name]
    gateType = [And | _ <- P.string "AND"] P.<|> [Xor | _ <- P.string "XOR"] P.<|> [Or | _ <- P.string "OR"]
    name = [xs | xs <- P.count 3 P.item]

evaluate :: [Gate] -> M.Map String Integer -> M.Map String Integer
evaluate gates done = maybe done (\(Gate which a b c) -> evaluate gates (M.insert c (eval which a b) done)) $ next
  where
    next = find (\(Gate _ a b c) -> M.member a done && M.member b done && M.notMember c done) gates
    eval And a b = if (done M.! a, done M.! b) == (1, 1) then 1 else 0
    eval Xor a b = if (done M.! a, done M.! b) == (1, 0) || (done M.! a, done M.! b) == (0, 1) then 1 else 0
    eval Or a b = if done M.! a == 1 || done M.! b == 1 then 1 else 0

getVal :: M.Map String Integer -> Integer
getVal vals = foldr (\a b -> a + b * 2) 0 $ map snd $ filter ((== 'z') . head . fst) $ M.toAscList vals

findIllegal :: [Gate] -> [Gate]
findIllegal gates = nub $ concatMap (\p -> filter (not . p) gates) [rule1, rule2, xorRule, andRule]
  where
    rule1 (Gate _ _ _ "z45") = True
    rule1 (Gate which _ _ ('z' : _)) = which == Xor
    rule1 _ = True
    rule2 (Gate which a b c) = if sort [head a, head b] == ['x', 'y'] || head c == 'z' then True else which /= Xor
    xorRule (Gate _ "x00" "y00" _) = True
    xorRule (Gate Xor ('x' : _) ('y' : _) o) = Xor `elem` searchInputs o
    xorRule _ = True
    andRule (Gate _ "x00" "y00" _) = True
    andRule (Gate And _ _ o) = Or `elem` searchInputs o
    andRule _ = True
    searchInputs x = mapMaybe (\(Gate which a b _) -> if x == a || x == b then Just which else Nothing) gates

getString :: [Gate] -> String
getString illegalGates = intercalate "," $ sort $ map (\(Gate _ _ _ c) -> c) $ illegalGates
