-- | Index-preserving Core 3 syntax. Indices include imports. A group binds
-- all its types simultaneously. Float immediates retain their exact bits.
module Language.WebAssembly.Core.AST where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Word
import Language.WebAssembly.AST (Access, Instruction)

type Index = Int

data Heap
  = Defined Index
  | Func
  | Extern
  | Any
  | EqRef
  | I31
  | StructRef
  | ArrayRef
  | Exn
  | None
  | NoExtern
  | NoFunc
  | NoExn
  deriving (Eq, Ord, Show)

data Type = I32 | I64 | F32 | F64 | V128 | Ref Bool Heap deriving (Eq, Ord, Show)

data Storage = Packed8 | Packed16 | Value Type deriving (Eq, Ord, Show)

data Field = Field Storage Bool deriving (Eq, Ord, Show)

data Shape = Function [Type] [Type] | Struct [Field] | Array Field deriving (Eq, Ord, Show)

data Sub = Sub Bool [Index] Shape deriving (Eq, Ord, Show)

type Group = [Sub]

data Limits = Limits Bool Integer (Maybe Integer) deriving (Eq, Show)

data Table = Table Type Limits deriving (Eq, Show)

data Global = Global Type Bool deriving (Eq, Show)

data External = FunctionType Index | TableType Table | MemoryType Limits | GlobalType Global | TagType Index deriving (Eq, Show)

data Kind = Functions | Tables | Memories | Globals | Tags deriving (Eq, Enum, Show)

data Mode = Passive | Declarative | Active Index Expr deriving (Eq, Show)

data Element = Element Mode Type [Expr] deriving (Eq, Show)

data Body = Body [(Index, Type)] Expr deriving (Eq, Show)

data Module = Module
  { groups :: [Group],
    imports :: [(Text, Text, External)],
    functions :: [Index],
    tables :: [(Table, Maybe Expr)],
    memories :: [Limits],
    tags :: [Index],
    globals :: [(Global, Expr)],
    exports :: [(Text, Kind, Index)],
    start :: Maybe Index,
    elements :: [Element],
    dataCount :: Maybe Index,
    bodies :: [Body],
    segments :: [(Mode, ByteString)],
    custom :: [(Text, ByteString)]
  }
  deriving (Eq, Show)

emptyModule :: Module
emptyModule = Module [] [] [] [] [] [] [] [] Nothing [] Nothing [] [] []

type Expr = [Op]

data BlockType = Empty | Single Type | Signature Index deriving (Eq, Show)

data Catch = Catch Bool (Maybe Index) Index deriving (Eq, Show)

data Address = Address Index Index Integer deriving (Eq, Show)

data Unary
  = Throw
  | Br
  | BrIf
  | Call
  | TailCall
  | CallRef
  | TailCallRef
  | LocalGet
  | LocalSet
  | LocalTee
  | GlobalGet
  | GlobalSet
  | TableGet
  | TableSet
  | MemorySize
  | MemoryGrow
  | RefFunc
  | BrOnNull
  | BrOnNonNull
  deriving (Eq, Enum, Bounded, Show)

data Bulk
  = MemoryInit
  | DataDrop
  | MemoryCopy
  | MemoryFill
  | TableInit
  | ElemDrop
  | TableCopy
  | TableGrow
  | TableSize
  | TableFill
  deriving (Eq, Enum, Bounded, Show)

data GC
  = StructNew
  | StructDefault
  | StructGet
  | StructGetS
  | StructGetU
  | StructSet
  | ArrayNew
  | ArrayDefault
  | ArrayFixed
  | ArrayData
  | ArrayElem
  | ArrayGet
  | ArrayGetS
  | ArrayGetU
  | ArraySet
  | ArrayLen
  | ArrayFill
  | ArrayCopy
  | ArrayInitData
  | ArrayInitElem
  deriving (Eq, Enum, Bounded, Show)

data Op
  = Unreachable
  | Nop
  | Block BlockType Expr
  | Loop BlockType Expr
  | If BlockType Expr Expr
  | TryTable BlockType [Catch] Expr
  | ThrowRef
  | Return
  | Drop
  | Select (Maybe Type)
  | Indexed Unary Index
  | BrTable [Index] Index
  | Indirect Bool Index Index
  | Access Access Address
  | Const32 Integer
  | Const64 Integer
  | Float32 Word32
  | Float64 Word64
  | Numeric Instruction
  | Saturate Index
  | Vector Text (Maybe Address) [Word8]
  | RefNull Heap
  | RefIsNull
  | RefEq
  | RefAsNonNull
  | Bulk Bulk [Index]
  | Managed GC [Index]
  | RefCast Bool Bool Heap
  | BranchCast Bool Index Bool Heap Bool Heap
  | AnyConvertExtern
  | ExternConvertAny
  | RefI31
  | I31Get Bool
  deriving (Eq, Show)
