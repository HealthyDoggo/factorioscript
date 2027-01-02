module IR.Pretty where

import IR.Types

import Data.Text (Text)    
import qualified Data.Text as T (show)
import Data.Map.Strict (toAscList)
-- InstrStream Pretty Printer

prettyInstrStream :: InstrStream -> Text
prettyInstrStream []     = ""
prettyInstrStream (i:is) = (prettyInstr i) <> "\n" <> (prettyInstrStream is)

prettyInstr :: Instr -> Text
prettyInstr (Eval (Name n) e)                   = n <> " <- " <> prettyIExpr e
prettyInstr (FeedbackRef (Name i) (Name n))     = n <> " <- FeedbackRef " <> i
prettyInstr (Update (Name n) os)                = n <> " <- " <> prettyOpds os
prettyInstr (IInput p (Name n))                 = n <> " <- Input, " <> prettyPort p
prettyInstr (IOutput p (Name n) _)              = n <> " -> Output, " <> prettyPort p

prettyPort :: Port -> Text
prettyPort (Port (Signal s) (Nothing))   = s <> " (unlabeled)"
prettyPort (Port (Signal s) (Just l))    = s <> " (wire: " <> l <> ")"

prettyOpds :: [Operand] -> Text
prettyOpds []       = "" -- shouldn't ever be called. Would suggest update of nothing - maybe future IRError goes here?
prettyOpds [o]      = prettyOpd o -- this case is explicit instead of just [] to avoid c = a u+ b u+ 
prettyOpds (o:os)   = prettyOpd o <> " u+ " {- a special operator here is used to differentiate to expression in 2 values -}  <> prettyOpds os

prettyOpd :: Operand -> Text
prettyOpd (OLit (Lit l))    = T.show l
prettyOpd (OVar (Name n))   = n

prettyIExpr :: IExpr -> Text
prettyIExpr (EConst c)                          = T.show c
prettyIExpr (EArith op o1 o2)                   = prettyOpd o1 <> prettyArithOp op <> prettyOpd o2
prettyIExpr (EDecide op o1 o2 OutOne)           = prettyOpd o1 <> prettyCmpOp op <> prettyOpd o2 -- implied default output (1)
prettyIExpr (EDecide op o1 o2 (OutOperand o3))  = prettyOpd o1 <> prettyCmpOp op <> prettyOpd o2 <> ", outputting " <> prettyOpd o3


prettyArithOp :: ArithOp -> Text
prettyArithOp Add = " + "
prettyArithOp Sub = " - "
prettyArithOp Mul = " * "
prettyArithOp Div = " / "
prettyArithOp Exp = " ^ "
prettyArithOp Mod = " % "

prettyCmpOp :: CmpOp -> Text
prettyCmpOp Equal    = " == "
prettyCmpOp NotEqual = " != "
prettyCmpOp Less     = " < "
prettyCmpOp Greater  = " > "
prettyCmpOp LessEq   = " <= "
prettyCmpOp GreaterEq = " >= "

--------------------------------
-- Pretty printer for graph form
--------------------------------

prettyIR :: IR -> Text
prettyIR m = T.show $ toAscList m
-- TODO: make this cleaner and show an actual graph. (#37)