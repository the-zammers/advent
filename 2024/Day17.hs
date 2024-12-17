module Day17 (day17) where

import qualified Data.Array as A
import Data.Bits
import Data.Functor.Identity
import Data.Ix
import Data.Map ((!))
import qualified Data.Map as M
import qualified Parser as P
import qualified Parser as ST

data Program = Program {pointer :: Integer, instructs :: A.Array Integer Instruction}
    deriving (Show)

data Instruction = Instruction {opcode :: Opcode, literalOperand :: Integer, comboOperand :: Operand}
    deriving (Eq, Show)

data Opcode = Adv | Bxl | Bst | Jnz | Bxc | Out | Bdv | Cdv
    deriving (Eq, Ord, Enum, Bounded, Show)

data Operand = Literal Integer | RegRef Char | Invalid
    deriving (Eq, Show)

type Registers = M.Map Char Integer

day17 :: String -> IO ()
day17 contents = do
    let state = maybe (error "no parse") fst $ P.parse parser contents
    print $ fst $ runIdentity $ ST.runSM execute state
    print $ findQuine [2, 4, 1, 5, 7, 5, 0, 3, 4, 0, 1, 6, 5, 5, 3, 0]

parser :: P.Parser Maybe (Registers, Program)
parser = [(M.fromList regs, prog) | regs <- P.endBy register (P.char '\n'), _ <- P.char '\n', prog <- program]
  where
    register = [(c, toInteger v) | _ <- P.string "Register ", c <- P.item, _ <- P.string ": ", v <- P.nat]
    program = [Program 0 (A.listArray (0, (toInteger $ length is) - 1) is) | _ <- P.string "Program: ", is <- P.sepBy instruction (P.char ',')]
    instruction = [Instruction (toOpcode opc) (toInteger v) (toOperand v) | opc <- P.nat, _ <- P.char ',', v <- P.nat]
    toOpcode x = [minBound .. maxBound] !! x
    toOperand x
        | inRange (0, 3) x = Literal $ toInteger x
        | x == 7 = Invalid
        | otherwise = case x of 4 -> RegRef 'A'; 5 -> RegRef 'B'; 6 -> RegRef 'C'; _ -> error "invalid register"

execute :: ST.StateM Identity (Registers, Program) [Integer]
execute = do
    (regs :: Registers, prog) <- ST.fetch
    if inRange (A.bounds $ instructs prog) (pointer prog)
        then case (instructs prog) A.! (pointer prog) of
            Instruction Adv _ c -> modReg 'A' c (\a x -> shift a (negate $ fromIntegral $ x)) >> advance
            Instruction Bxl x _ -> modReg 'B' (Literal 0) (\b _ -> xor b x) >> advance
            Instruction Bst _ c -> modReg 'B' c (\_ x -> x .&. 7) >> advance
            -- Jnz is not totally faithful: only works when jumping to a multiple of two
            Instruction Jnz x _
                | regs ! 'A' == 0 -> advance
                | otherwise -> ST.update (\(regs', prog') -> (regs' :: Registers, prog'{pointer = x `div` 2})) >> nonadvance
            Instruction Bxc _ _ -> modReg 'B' (Literal 0) (\b _ -> xor b (regs ! 'C')) >> advance
            Instruction Out _ c -> evalCombo c >>= \x -> ((x .&. 7) :) <$> advance
            Instruction Bdv _ c -> modReg 'B' c (\_ x -> shift (regs ! 'A') (negate $ fromIntegral $ x)) >> advance
            Instruction Cdv _ c -> modReg 'C' c (\_ x -> shift (regs ! 'A') (negate $ fromIntegral $ x)) >> advance
        else
            pure []
  where
    modReg :: Char -> Operand -> (Integer -> Integer -> Integer) -> ST.StateM Identity (Registers, Program) (Registers, Program)
    modReg c o f = evalCombo o >>= \x -> ST.update (\(regs, prog) -> (M.adjust (flip f x) c regs, prog :: Program))
    advance, nonadvance :: ST.StateM Identity (Registers, Program) [Integer]
    advance = ST.update (\(regs, prog) -> (regs :: Registers, prog{pointer = pointer prog + 1})) >> nonadvance
    nonadvance = execute
    evalCombo :: Operand -> ST.StateM Identity (Registers, Program) Integer
    evalCombo (Literal x) = pure x
    evalCombo (RegRef c) = do (regs, _prog :: Program) <- ST.fetch; pure $ regs ! c
    evalCombo Invalid = undefined

findQuine :: [Integer] -> Integer
findQuine = minimum . foldr (\goal thusFar -> [(curr .<<. 3) + i | curr <- thusFar, i <- [0 .. 7], wouldPrint curr i == goal]) [0]
  where
    -- calculated manually using my specific input
    wouldPrint a b = ((b .^. 5) .^. (((a .<<. 3) + b) .>>. (fromIntegral b .^. 5) .^. 6)) .&. 7
