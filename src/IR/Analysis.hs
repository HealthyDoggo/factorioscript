module IR.Analysis where

import IR.Types

import Data.Text (Text)

defs :: Instr -> [Name]
defs = error "TODO: defs"
uses :: Instr -> [Name]
uses = error "TODO: uses"
-- wellFormed :: IR -> [IRError]
prettyIR :: IR -> Text
prettyIR = error "TODO: prettyIR"