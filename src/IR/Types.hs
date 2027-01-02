module IR.Types where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Map.Strict (Map)
import Data.Set (Set)

newtype Name = Name Text deriving (Eq, Ord, Show)

newtype Lit = Lit Int deriving (Eq, Ord, Show)
newtype Signal = Signal Text deriving (Eq, Ord, Show)

data Port = Port
    { portSignal :: Signal
    , portLabel :: Maybe Text
    } deriving (Eq, Show)

data ArithOp = Add | Sub | Mul | Div | Exp | Mod
    deriving (Eq, Show)

data CmpOp = Equal | NotEqual | Less | Greater | LessEq | GreaterEq
    deriving (Eq, Show)

data Operand = OVar Name | OLit Lit deriving (Eq, Show)

data DOut = OutOne | OutOperand Operand deriving (Eq, Show)

data IExpr -- exactly one combinator's worth of operations
    = EConst Int -- constant; can be combinator or value in menu, not yet differentiated here
    | EArith ArithOp Operand Operand -- arithmetic: a arith b
    | EDecide CmpOp Operand Operand DOut -- decider: if a cmp b then output
    deriving (Eq, Show)

data Instr
    = Eval          Name IExpr -- name := one combinator's expression
    | FeedbackRef   Name Name -- name of input, name of delayed output
    | Update        Name [Operand] -- sum by wire merging, not combinators; seperate as 0 tick cost.
    | IInput        Port Name -- incoming wires
    | IOutput       Port Name Name -- outgoing wires; the second name is arbitrary for grpah formation
    deriving (Eq, Show)

type InstrStream = [Instr] -- easier to build initially than map form.


allocatable :: [Signal] -- list of all factorio signals that can be allocated. for now, just Signal-A through Z and Signal-0 through 9.
allocatable = map (Signal . ("Signal-" <>)) (letters <> digits) -- Signal-A, Signal-Z, Signal-9, etc.
    where
        letters = map T.singleton ['A' .. 'Z'] -- A to Z as Text
        digits  = map (T.pack . show) [0 :: Int .. 9] -- explicit type to avoid default warning

----------------------------------------
-- Typing for IR's graph form
----------------------------------------

type IR = Map Name OpNode -- each value as a node in a graph
{- Worth noting here that we don't use the builtin Data.Graph in order to have more choice in the data associated
with edges and nodes, as well as faster lookup of nodes by variable name. -}

data EdgeType
    = Acyclic
    | Recursive -- we provide this data with each edge so DAGs are maintained even with cyclical recursive patterns.
    deriving (Eq, Ord, Show)

data Edge = Edge
    { edgeTarget    :: Name -- no need to store soure as that is where it is accessed from.
    , edgeType      :: EdgeType
    } deriving (Eq, Ord, Show)

data OpNode = OpNode
    { nodeInstr :: Instr -- what instruction is performed to calculate this node.
    , nodeDefs  :: Set Name -- avoids recalculation
    , nodeUses  :: Set Name -- same as above
    , nodeOut   :: [Edge] -- edgeTargets will be equal to things that use what this defines
    } deriving (Eq, Show)


