module IR.Analysis where

import IR.Types
import qualified Data.Map.Strict as M (fromList)
import qualified Data.Set as S (fromList)

defs :: Instr -> [Name]
defs (Eval n _)         = [n]
defs (FeedbackRef _ n)  = [n]
defs (Update n _)       = [n]
defs (IInput _ n)       = [n]
defs (IOutput _ _ _)      = []

uses :: Instr -> [Name]
uses (Eval _ e)         = [n | (OVar n) <- (evalOpds e)]
uses (FeedbackRef n _)  = [n]
uses (Update _ os)      = [n | (OVar n) <- os]
uses (IOutput _ n _)      = [n]
uses (IInput _ _)       = []


evalOpds :: IExpr -> [Operand]
-- NOTE: this function may produce duplicate operands. Deduplication is possible but unneeded.
evalOpds (EArith _ o1 o2)                   = [o1, o2]
evalOpds (EDecide _ o1 o2 (OutOne))         = [o1, o2]
evalOpds (EDecide _ o1 o2 (OutOperand o3))  = [o1, o2, o3]
evalOpds (EConst _)                         = []


-- wellFormed :: InstrStream -> [IRError]
-- TODO: implement after IRError is implemented.

instrStreamtoIR :: InstrStream -> IR
instrStreamtoIR is = M.fromList [(instrName i, instrToNode i) | i <- is]


instrToNode :: Instr -> OpNode
instrToNode i = OpNode i (S.fromList $ defs i) (S.fromList $ uses i) []

instrName :: Instr -> Name
instrName (Eval n _)        = n
instrName (FeedbackRef _ n) = n
instrName (Update n _)      = n
instrName (IInput _ n)      = n
instrName (IOutput _ _ n)   = n

