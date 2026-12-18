module IR.Builder where
import IR.Types (Value)

type Build = State BuildState
runBuild :: Build a -> (a, IR)
freshValue :: Build Value
emit :: Instr -> Build () -- no helpful result
constant :: Int -> Build Value
arith :: ArithOp -> Value -> Value -> Build Value
decide :: CmpOp -> Value -> Value -> Build Value
input :: Name -> Build Value
output :: Name -> Value -> Build ()