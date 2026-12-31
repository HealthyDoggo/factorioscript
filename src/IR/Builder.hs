module IR.Builder where
import IR.Types (Name, Instr, ArithOp, CmpOp, InstrStream)
import Control.Monad.State (State)


data BuildState = BuildState
    { nextId :: Int
    , instrs :: [Instr] -- instructions emitted so far, newest first
    }

type Build = State BuildState


runBuild :: Build a -> (a, InstrStream)
runBuild = error "TODO: runBuild"

freshName :: Build Name
freshName = error "TODO: freshName (IR)"

emit :: Instr -> Build () -- no helpful result
emit = error "TODO: emit (IR)"

constant :: Int -> Build Name
constant = error "TODO: constant (IR)"

arith :: ArithOp -> Name -> Name -> Build Name
arith = error "TODO: arith (IR builder)"

decide :: CmpOp -> Name -> Name -> Build Name
decide = error "TODO: decide (IR builder)"

input :: Name -> Build Name
input = error "TODO: input (IR builder)"

output :: Name -> Name -> Build ()
output = error "TODO: output (IR builder)"
