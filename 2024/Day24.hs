module Day24 (day24) where

import Data.List (intercalate, nub, sort)
import qualified Data.Map as M
import Data.Maybe (mapMaybe, maybeToList)
import qualified Parser as P

data GateType = And | Or | Xor
    deriving (Eq, Show)

evalGateType :: GateType -> (Bool -> Bool -> Bool)
evalGateType = \case And -> (&&); Or -> (||); Xor -> (/=)

data Gate = Gate GateType String String String
    deriving (Eq, Show)

type Bit = Bool

day24 :: String -> IO ()
day24 contents = do
    let (inputs, gates) = maybe (error "no parse") fst $ P.parse parser contents
    print $ getVal $ evaluate gates inputs
    putStrLn $ getString $ findIllegal gates

parser :: P.Parser Maybe (M.Map String Bit, [Gate])
parser = [(M.fromList is, gs) | is <- P.sepBy input (P.char '\n'), _ <- P.string "\n\n", gs <- P.sepBy gate (P.char '\n')]
  where
    input = [(x, val) | x <- name, _ <- P.string ": ", val <- bit]
    gate = [Gate which a b c | a <- name, _ <- P.char ' ', which <- gateType, _ <- P.char ' ', b <- name, _ <- P.string " -> ", c <- name]
    name = P.replicateM 3 P.item
    bit = [True | _ <- P.char '1'] P.<|> [False | _ <- P.char '0']
    gateType = [And | _ <- P.string "AND"] P.<|> [Xor | _ <- P.string "XOR"] P.<|> [Or | _ <- P.string "OR"]

specialWire :: String -> Maybe Char
specialWire ('x' : _) = Just 'x'
specialWire ('y' : _) = Just 'y'
specialWire ('z' : _) = Just 'z'
specialWire _ = Nothing

evaluate :: [Gate] -> M.Map String Bit -> M.Map String Bit
evaluate gates done
    | null next = done
    | otherwise = evaluate gates $ M.union done next
  where
    next = M.fromList [(c, evalGateType which a' b') | Gate which a b c <- gates, M.notMember c done, a' <- access a, b' <- access b]
    access = maybeToList . (done M.!?)

getVal :: M.Map String Bit -> Integer
getVal vals = foldr (\a b -> (if a then 1 else 0) + b * 2) 0 $ map snd $ filter ((== Just 'z') . specialWire . fst) $ M.toAscList vals

findIllegal :: [Gate] -> [Gate]
findIllegal gates = nub $ concatMap (\p -> filter (not . p) gates) [rule1, rule2, xorRule, andRule]
  where
    rule1 (Gate _ _ _ "z45") = True
    rule1 (Gate which _ _ ('z' : _)) = which == Xor
    rule1 _ = True
    rule2 (Gate which a b c) = if sort [specialWire a, specialWire b] == [Just 'x', Just 'y'] || specialWire c == Just 'z' then True else which /= Xor
    xorRule (Gate _ "x00" "y00" _) = True
    xorRule (Gate Xor ('x' : _) ('y' : _) o) = Xor `elem` searchInputs o
    xorRule _ = True
    andRule (Gate _ "x00" "y00" _) = True
    andRule (Gate And _ _ o) = Or `elem` searchInputs o
    andRule _ = True
    searchInputs x = mapMaybe (\(Gate which a b _) -> if x == a || x == b then Just which else Nothing) gates

getString :: [Gate] -> String
getString illegalGates = intercalate "," $ sort $ map (\(Gate _ _ _ c) -> c) $ illegalGates
