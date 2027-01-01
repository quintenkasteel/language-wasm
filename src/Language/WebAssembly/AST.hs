{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}
module Language.WebAssembly.AST where

import Data.ByteString (ByteString)
import Data.Int (Int32, Int64)
import Data.Text (Text)
import Data.Word (Word8, Word32, Word64)

newtype LocalIdx = LocalIdx Word32 deriving (Eq, Ord, Show)
newtype FuncIdx = FuncIdx Word32 deriving (Eq, Ord, Show)

newtype TypeIdx = TypeIdx Word32 deriving (Eq, Ord, Show)
data Nullability = Nullable | NonNull deriving (Eq, Ord, Show)
data ValueType = I32 | I64 | F32 | F64 | V128 | ExternRef | FuncRef | Ref Nullability TypeIdx deriving (Eq, Ord, Show)
data Signature = FunctionType [ValueType] [ValueType] deriving (Eq, Ord, Show)

-- | Convenience syntax for zero or one result. Match on FunctionType when
-- consuming arbitrary signatures.
pattern Signature :: [ValueType] -> Maybe ValueType -> Signature
pattern Signature ps r <- FunctionType ps (singleResult -> Just r) where
  Signature ps r = FunctionType ps (maybe [] pure r)

singleResult :: [a] -> Maybe (Maybe a)
singleResult [] = Just Nothing
singleResult [x] = Just (Just x)
singleResult _ = Nothing
data Import = Import Text Text Signature deriving (Eq, Ord, Show)
newtype GlobalIdx = GlobalIdx Word32 deriving (Eq, Ord, Show)
data Export = Export Text FuncIdx | ExportMemory Text | ExportTable Text
            | ExportGlobal Text GlobalIdx deriving (Eq, Ord, Show)

-- | Imports precede definitions in the function index space.
data Module = ModuleWith Resources [Import] [Function] [Export] deriving (Eq, Ord, Show)

-- | Convenience constructor for modules without extra resources.
pattern Module :: [Import] -> [Function] -> [Export] -> Module
pattern Module is fs es <- ModuleWith _ is fs es where
  Module is fs es = ModuleWith emptyResources is fs es
{-# COMPLETE Module #-}

data Limits = Limits Word32 (Maybe Word32) deriving (Eq, Ord, Show)
data Global = Global ValueType Bool Instruction deriving (Eq, Ord, Show)
data Field = Field ValueType Bool deriving (Eq, Ord, Show)
data Composite = Struct [Field] | Array Field | FuncType Signature deriving (Eq, Ord, Show)

-- | Explicit types form one recursive group before inferred function types.
data Resources = Resources
  { recTypes :: [Composite]
  , memory :: Maybe Limits
  , table :: Maybe Limits
  , globals :: [Global]
  , start :: Maybe FuncIdx
  , declaredFunctions :: [FuncIdx]
  , elements :: [(Int32,[FuncIdx])]
  , segments :: [(Int32,ByteString)]
  } deriving (Eq, Ord, Show)

emptyResources :: Resources
emptyResources = Resources [] Nothing Nothing [] Nothing [] [] []

-- | Alignment is a base-two exponent. Offset is measured in bytes.
data MemArg = MemArg Word32 Word32 deriving (Eq, Ord, Show)
data Access = Load32 | Load64 | LoadF32 | LoadF64
  | Load8S | Load8U | Load16S | Load16U
  | Load64_8S | Load64_8U | Load64_16S | Load64_16U | Load64_32S | Load64_32U
  | Store32 | Store64 | StoreF32 | StoreF64 | Store8 | Store16
  | Store64_8 | Store64_16 | Store64_32
  deriving (Bounded, Enum, Eq, Ord, Show)

-- | Parameters precede additional locals in the local index space.
data Function = Function Signature [ValueType] [Instruction] deriving (Eq, Ord, Show)

data Instruction
  = LocalGet LocalIdx | LocalSet LocalIdx | LocalTee LocalIdx
  | I32Const Int32 | I64Const Int64
  | F32Const Word32 | F64Const Word64
  | Call FuncIdx | ReturnCall FuncIdx | Drop | Select | Nop | Unreachable | Return
  | GlobalGet GlobalIdx | GlobalSet GlobalIdx | CallIndirect Signature
  | Access Access MemArg | MemorySize | MemoryGrow | MemoryFill | MemoryCopy
  | RefNull TypeIdx | RefFunc FuncIdx | RefIsNull | RefAsNonNull
  | CallRef TypeIdx | ReturnCallRef TypeIdx
  | StructNew TypeIdx | StructNewDefault TypeIdx
  | StructGet TypeIdx Word32 | StructSet TypeIdx Word32
  | ArrayNew TypeIdx | ArrayNewDefault TypeIdx | ArrayGet TypeIdx | ArraySet TypeIdx | ArrayLen
  | ArrayNewFixed TypeIdx Word32 | ArrayCopy TypeIdx TypeIdx
  | Simd Text (Maybe MemArg) [Word8]
  | BlockSig Signature [Instruction]
  | LoopSig Signature [Instruction]
  | IfSig Signature [Instruction] [Instruction]
  | Br LabelIdx | BrIf LabelIdx | BrTable [LabelIdx] LabelIdx
  | I32Eqz | I32Eq | I32Ne | I32LtS | I32LtU
  | I32GtS | I32GtU | I32LeS | I32LeU | I32GeS
  | I32GeU | I64Eqz | I64Eq | I64Ne | I64LtS
  | I64LtU | I64GtS | I64GtU | I64LeS | I64LeU
  | I64GeS | I64GeU | F32Eq | F32Ne | F32Lt
  | F32Gt | F32Le | F32Ge | F64Eq | F64Ne
  | F64Lt | F64Gt | F64Le | F64Ge | I32Clz
  | I32Ctz | I32Popcnt | I32Add | I32Sub | I32Mul
  | I32DivS | I32DivU | I32RemS | I32RemU | I32And
  | I32Or | I32Xor | I32Shl | I32ShrS | I32ShrU
  | I32Rotl | I32Rotr | I64Clz | I64Ctz | I64Popcnt
  | I64Add | I64Sub | I64Mul | I64DivS | I64DivU
  | I64RemS | I64RemU | I64And | I64Or | I64Xor
  | I64Shl | I64ShrS | I64ShrU | I64Rotl | I64Rotr
  | F32Abs | F32Neg | F32Ceil | F32Floor | F32Trunc
  | F32Nearest | F32Sqrt | F32Add | F32Sub | F32Mul
  | F32Div | F32Min | F32Max | F32Copysign | F64Abs
  | F64Neg | F64Ceil | F64Floor | F64Trunc | F64Nearest
  | F64Sqrt | F64Add | F64Sub | F64Mul | F64Div
  | F64Min | F64Max | F64Copysign | I32WrapI64 | I32TruncF32S
  | I32TruncF32U | I32TruncF64S | I32TruncF64U | I64ExtendI32S | I64ExtendI32U
  | I64TruncF32S | I64TruncF32U | I64TruncF64S | I64TruncF64U | F32ConvertI32S
  | F32ConvertI32U | F32ConvertI64S | F32ConvertI64U | F32DemoteF64 | F64ConvertI32S
  | F64ConvertI32U | F64ConvertI64S | F64ConvertI64U | F64PromoteF32 | I32ReinterpretF32
  | I64ReinterpretF64 | F32ReinterpretI32 | F64ReinterpretI64 | I32Extend8S | I32Extend16S
  | I64Extend8S | I64Extend16S | I64Extend32S
  deriving (Eq, Ord, Show)

newtype LabelIdx = LabelIdx Word32 deriving (Eq, Ord, Show)

pattern Block :: Maybe ValueType -> [Instruction] -> Instruction
pattern Block t xs = BlockSig (Signature [] t) xs

pattern Loop :: Maybe ValueType -> [Instruction] -> Instruction
pattern Loop t xs = LoopSig (Signature [] t) xs

pattern If :: Maybe ValueType -> [Instruction] -> [Instruction] -> Instruction
pattern If t yes no = IfSig (Signature [] t) yes no
