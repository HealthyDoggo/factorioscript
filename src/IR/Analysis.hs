module IR.Analysis where

import IR.Types

import Data.Text (Text)

defs :: Instr -> [Name]
defs (Eval n _)         = [n]
defs (FeedbackRef _ n)  = [n]
defs (Update n _)       = [n]
defs (IInput _ n)       = [n]
defs (IOutput _ _)      = []

uses :: Instr -> [Name]
uses (Eval _ e)         = [n | (OVar n) <- (evalOpds e)]
uses (FeedbackRef n _)  = [n]
uses (Update _ os)      = [n | (OVar n) <- os]
uses (IOutput _ n)      = [n]
uses (IInput _ _)       = []


evalOpds :: IExpr -> [Operand]
-- NOTE: this function may produce duplicate operands. Deduplication is possible but unneeded.
evalOpds (EArith _ o1 o2)                   = [o1, o2]
evalOpds (EDecide _ o1 o2 (OutOne))         = [o1, o2]
evalOpds (EDecide _ o1 o2 (OutOperand o3))  = [o1, o2, o3]
evalOpds (EConst _)                         = []


-- wellFormed :: IR -> [IRError]
prettyIR :: IR -> Text
prettyIR = error "TODO: prettyIR"