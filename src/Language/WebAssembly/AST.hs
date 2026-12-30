module Language.WebAssembly.AST where

import Data.Int (Int32, Int64)
import Data.Text (Text)
import Data.Word (Word32)

newtype LocalIdx = LocalIdx Word32 deriving (Eq, Show)
newtype FuncIdx = FuncIdx Word32 deriving (Eq, Show)

data ValueType = I32 | I64 deriving (Eq, Ord, Show)
data Signature = Signature [ValueType] (Maybe ValueType) deriving (Eq, Ord, Show)
data Import = Import Text Text Signature deriving (Eq, Show)
data Export = Export Text FuncIdx deriving (Eq, Show)

-- | Imports precede definitions in the function index space.
data Module = Module [Import] [Function] [Export] deriving (Eq, Show)

-- | Parameters precede additional locals in the local index space.
data Function = Function Signature [ValueType] [Instruction] deriving (Eq, Show)

data Instruction
  = LocalGet LocalIdx | LocalSet LocalIdx | LocalTee LocalIdx
  | I32Const Int32 | I64Const Int64
  | I32Add | I32Sub | I32Mul | I64Add | I64Sub | I64Mul
  | Call FuncIdx | Drop
  deriving (Eq, Show)
