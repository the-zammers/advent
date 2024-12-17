module Day17 (day17) where

import qualified Data.Array.IArray as A
import Data.Bifunctor (first, second)
import Data.Bits ((.&.), (.<<.), (.>>.), (.^.))
import Data.Functor.Identity (Identity, runIdentity)
import Data.List ((!?))
import qualified Data.Map as M
import qualified Parser as P
import qualified Parser as ST (StateM, fetch, runSM, update)

-- | Overall state monad types
type Simulation = ST.StateM Identity State

type State = (Registers, Program)

stateParser :: P.Parser Maybe State
stateParser = [(regs, prog) | regs <- registersParser, _ <- P.char '\n', prog <- programParser]

-- | Map of registers to their (unbounded) values
type Registers = M.Map Char Integer

registersParser :: P.Parser Maybe Registers
registersParser = M.fromList <$> P.endBy register (P.char '\n')
  where
    register = (,) <$> P.between (P.string "Register ") (P.string ": ") P.item <*> P.nat

-- | Program counter paired with array of executable instructions
data Program = Program {pointer :: Integer, instructs :: A.Array Integer Instruction}
    deriving (Show)

programParser :: P.Parser Maybe Program
programParser = [Program 0 (A.listArray (0, (toInteger $ length is) - 1) is) | _ <- P.string "Program: ", is <- P.sepBy instruction (P.char ',')]

-- | Instruction and operand datatypes
data Instruction = Adv Operand | Bxl Integer | Bst Operand | Jnz Integer | Bxc | Out Operand | Bdv Operand | Cdv Operand
    deriving (Eq, Show)

data Operand = Literal Integer | RegRef Char | Invalid
    deriving (Eq, Show)

instruction :: P.Parser Maybe Instruction
instruction = P.choice [litOpcode, oprOpcode, nullOpcode]
  where
    opCode f ls = [f o v | Just o <- flip lookup ls <$> P.digit, _ <- P.char ',', v <- P.nat @_ @Integer]
    nullOpcode = opCode const [('4', Bxc)]
    litOpcode = opCode id [('1', Bxl), ('3', Jnz)]
    oprOpcode = opCode (\opr -> opr . toOperand) [('0', Adv), ('2', Bst), ('5', Out), ('6', Bdv), ('7', Cdv)]

toOperand :: Integer -> Operand
toOperand = maybe (error "cannot parse operand") id . (ops !?) . fromInteger
  where
    ops = [Literal 0, Literal 1, Literal 2, Literal 3, RegRef 'A', RegRef 'B', RegRef 'C', Invalid]

-- | Body of the code
day17 :: String -> IO ()
day17 contents = do
    let state = maybe (error "no parse") fst $ P.parse stateParser contents
    print $ fst $ runIdentity $ ST.runSM execute state
    print $ findQuine [2, 4, 1, 5, 7, 5, 0, 3, 4, 0, 1, 6, 5, 5, 3, 0]

-- Jnz is not totally faithful: only works when jumping to a multiple of two
execute :: Simulation [Integer]
execute = do
    (regs, prog) <- ST.fetch
    case (instructs prog) A.!? (pointer prog) of
        Just (Bxc) -> modReg 'B' (.^. (regs M.! 'C')) >> advance
        Just (Bxl x) -> modReg 'B' (.^. x) >> advance
        Just (Jnz x)
            | regs M.! 'A' /= 0 -> modPointer (const $ x `div` 2) >> execute
            | otherwise -> advance
        Just (Out c) -> evalCombo c >>= \x -> ((x .&. 7) :) <$> advance
        Just (Adv c) -> evalCombo c >>= \x -> modReg 'A' (.>>. x) >> advance
        Just (Bdv c) -> evalCombo c >>= \x -> modReg 'B' (const $ (regs M.! 'A') .>>. x) >> advance
        Just (Cdv c) -> evalCombo c >>= \x -> modReg 'C' (const $ (regs M.! 'A') .>>. x) >> advance
        Just (Bst c) -> evalCombo c >>= \x -> modReg 'B' (const $ x .&. 7) >> advance
        Nothing -> pure []
  where
    advance = modPointer succ >> execute

evalCombo :: (Integral i) => Operand -> Simulation i
evalCombo (Literal x) = pure $ fromInteger x
evalCombo (RegRef c) = do (regs, _) <- ST.fetch @_ @State; pure $ fromInteger $ regs M.! c
evalCombo Invalid = undefined

modReg :: Char -> (Integer -> Integer) -> Simulation State
modReg c f = ST.update (first $ M.adjust f c)

modPointer :: (Integer -> Integer) -> Simulation State
modPointer f = ST.update (second $ \prog -> prog{pointer = f (pointer prog)})

findQuine :: [Integer] -> Integer
findQuine = minimum . foldr (\goal thusFar -> [curr + i | curr <- (.<<. 3) <$> thusFar, i <- [0 .. 7], wouldPrint curr i == goal]) [0]
  where
    -- calculated manually using my specific input
    wouldPrint curr i = ((i .^. 5) .^. ((curr + i) .>>. (fromIntegral i .^. 5) .^. 6)) .&. 7
