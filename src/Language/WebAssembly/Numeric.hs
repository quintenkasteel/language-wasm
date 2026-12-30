{-# LANGUAGE OverloadedStrings #-}
module Language.WebAssembly.Numeric (numeric, byCode, byName, operators, accessInfo) where

import qualified Data.Map.Strict as M
import Data.Text (Text)
import Data.Word (Word8, Word32)
import Language.WebAssembly.AST

-- One source of truth for the contiguous scalar numeric opcode range.
operators :: [(Instruction, Word8, Text, [ValueType], ValueType)]
operators =
  [ (I32Eqz, 0x45, "i32.eqz", [I32], I32),
  (I32Eq, 0x46, "i32.eq", [I32, I32], I32),
  (I32Ne, 0x47, "i32.ne", [I32, I32], I32),
  (I32LtS, 0x48, "i32.lt_s", [I32, I32], I32),
  (I32LtU, 0x49, "i32.lt_u", [I32, I32], I32),
  (I32GtS, 0x4a, "i32.gt_s", [I32, I32], I32),
  (I32GtU, 0x4b, "i32.gt_u", [I32, I32], I32),
  (I32LeS, 0x4c, "i32.le_s", [I32, I32], I32),
  (I32LeU, 0x4d, "i32.le_u", [I32, I32], I32),
  (I32GeS, 0x4e, "i32.ge_s", [I32, I32], I32),
  (I32GeU, 0x4f, "i32.ge_u", [I32, I32], I32),
  (I64Eqz, 0x50, "i64.eqz", [I64], I32),
  (I64Eq, 0x51, "i64.eq", [I64, I64], I32),
  (I64Ne, 0x52, "i64.ne", [I64, I64], I32),
  (I64LtS, 0x53, "i64.lt_s", [I64, I64], I32),
  (I64LtU, 0x54, "i64.lt_u", [I64, I64], I32),
  (I64GtS, 0x55, "i64.gt_s", [I64, I64], I32),
  (I64GtU, 0x56, "i64.gt_u", [I64, I64], I32),
  (I64LeS, 0x57, "i64.le_s", [I64, I64], I32),
  (I64LeU, 0x58, "i64.le_u", [I64, I64], I32),
  (I64GeS, 0x59, "i64.ge_s", [I64, I64], I32),
  (I64GeU, 0x5a, "i64.ge_u", [I64, I64], I32),
  (F32Eq, 0x5b, "f32.eq", [F32, F32], I32),
  (F32Ne, 0x5c, "f32.ne", [F32, F32], I32),
  (F32Lt, 0x5d, "f32.lt", [F32, F32], I32),
  (F32Gt, 0x5e, "f32.gt", [F32, F32], I32),
  (F32Le, 0x5f, "f32.le", [F32, F32], I32),
  (F32Ge, 0x60, "f32.ge", [F32, F32], I32),
  (F64Eq, 0x61, "f64.eq", [F64, F64], I32),
  (F64Ne, 0x62, "f64.ne", [F64, F64], I32),
  (F64Lt, 0x63, "f64.lt", [F64, F64], I32),
  (F64Gt, 0x64, "f64.gt", [F64, F64], I32),
  (F64Le, 0x65, "f64.le", [F64, F64], I32),
  (F64Ge, 0x66, "f64.ge", [F64, F64], I32),
  (I32Clz, 0x67, "i32.clz", [I32], I32),
  (I32Ctz, 0x68, "i32.ctz", [I32], I32),
  (I32Popcnt, 0x69, "i32.popcnt", [I32], I32),
  (I32Add, 0x6a, "i32.add", [I32, I32], I32),
  (I32Sub, 0x6b, "i32.sub", [I32, I32], I32),
  (I32Mul, 0x6c, "i32.mul", [I32, I32], I32),
  (I32DivS, 0x6d, "i32.div_s", [I32, I32], I32),
  (I32DivU, 0x6e, "i32.div_u", [I32, I32], I32),
  (I32RemS, 0x6f, "i32.rem_s", [I32, I32], I32),
  (I32RemU, 0x70, "i32.rem_u", [I32, I32], I32),
  (I32And, 0x71, "i32.and", [I32, I32], I32),
  (I32Or, 0x72, "i32.or", [I32, I32], I32),
  (I32Xor, 0x73, "i32.xor", [I32, I32], I32),
  (I32Shl, 0x74, "i32.shl", [I32, I32], I32),
  (I32ShrS, 0x75, "i32.shr_s", [I32, I32], I32),
  (I32ShrU, 0x76, "i32.shr_u", [I32, I32], I32),
  (I32Rotl, 0x77, "i32.rotl", [I32, I32], I32),
  (I32Rotr, 0x78, "i32.rotr", [I32, I32], I32),
  (I64Clz, 0x79, "i64.clz", [I64], I64),
  (I64Ctz, 0x7a, "i64.ctz", [I64], I64),
  (I64Popcnt, 0x7b, "i64.popcnt", [I64], I64),
  (I64Add, 0x7c, "i64.add", [I64, I64], I64),
  (I64Sub, 0x7d, "i64.sub", [I64, I64], I64),
  (I64Mul, 0x7e, "i64.mul", [I64, I64], I64),
  (I64DivS, 0x7f, "i64.div_s", [I64, I64], I64),
  (I64DivU, 0x80, "i64.div_u", [I64, I64], I64),
  (I64RemS, 0x81, "i64.rem_s", [I64, I64], I64),
  (I64RemU, 0x82, "i64.rem_u", [I64, I64], I64),
  (I64And, 0x83, "i64.and", [I64, I64], I64),
  (I64Or, 0x84, "i64.or", [I64, I64], I64),
  (I64Xor, 0x85, "i64.xor", [I64, I64], I64),
  (I64Shl, 0x86, "i64.shl", [I64, I64], I64),
  (I64ShrS, 0x87, "i64.shr_s", [I64, I64], I64),
  (I64ShrU, 0x88, "i64.shr_u", [I64, I64], I64),
  (I64Rotl, 0x89, "i64.rotl", [I64, I64], I64),
  (I64Rotr, 0x8a, "i64.rotr", [I64, I64], I64),
  (F32Abs, 0x8b, "f32.abs", [F32], F32),
  (F32Neg, 0x8c, "f32.neg", [F32], F32),
  (F32Ceil, 0x8d, "f32.ceil", [F32], F32),
  (F32Floor, 0x8e, "f32.floor", [F32], F32),
  (F32Trunc, 0x8f, "f32.trunc", [F32], F32),
  (F32Nearest, 0x90, "f32.nearest", [F32], F32),
  (F32Sqrt, 0x91, "f32.sqrt", [F32], F32),
  (F32Add, 0x92, "f32.add", [F32, F32], F32),
  (F32Sub, 0x93, "f32.sub", [F32, F32], F32),
  (F32Mul, 0x94, "f32.mul", [F32, F32], F32),
  (F32Div, 0x95, "f32.div", [F32, F32], F32),
  (F32Min, 0x96, "f32.min", [F32, F32], F32),
  (F32Max, 0x97, "f32.max", [F32, F32], F32),
  (F32Copysign, 0x98, "f32.copysign", [F32, F32], F32),
  (F64Abs, 0x99, "f64.abs", [F64], F64),
  (F64Neg, 0x9a, "f64.neg", [F64], F64),
  (F64Ceil, 0x9b, "f64.ceil", [F64], F64),
  (F64Floor, 0x9c, "f64.floor", [F64], F64),
  (F64Trunc, 0x9d, "f64.trunc", [F64], F64),
  (F64Nearest, 0x9e, "f64.nearest", [F64], F64),
  (F64Sqrt, 0x9f, "f64.sqrt", [F64], F64),
  (F64Add, 0xa0, "f64.add", [F64, F64], F64),
  (F64Sub, 0xa1, "f64.sub", [F64, F64], F64),
  (F64Mul, 0xa2, "f64.mul", [F64, F64], F64),
  (F64Div, 0xa3, "f64.div", [F64, F64], F64),
  (F64Min, 0xa4, "f64.min", [F64, F64], F64),
  (F64Max, 0xa5, "f64.max", [F64, F64], F64),
  (F64Copysign, 0xa6, "f64.copysign", [F64, F64], F64),
  (I32WrapI64, 0xa7, "i32.wrap_i64", [I64], I32),
  (I32TruncF32S, 0xa8, "i32.trunc_f32_s", [F32], I32),
  (I32TruncF32U, 0xa9, "i32.trunc_f32_u", [F32], I32),
  (I32TruncF64S, 0xaa, "i32.trunc_f64_s", [F64], I32),
  (I32TruncF64U, 0xab, "i32.trunc_f64_u", [F64], I32),
  (I64ExtendI32S, 0xac, "i64.extend_i32_s", [I32], I64),
  (I64ExtendI32U, 0xad, "i64.extend_i32_u", [I32], I64),
  (I64TruncF32S, 0xae, "i64.trunc_f32_s", [F32], I64),
  (I64TruncF32U, 0xaf, "i64.trunc_f32_u", [F32], I64),
  (I64TruncF64S, 0xb0, "i64.trunc_f64_s", [F64], I64),
  (I64TruncF64U, 0xb1, "i64.trunc_f64_u", [F64], I64),
  (F32ConvertI32S, 0xb2, "f32.convert_i32_s", [I32], F32),
  (F32ConvertI32U, 0xb3, "f32.convert_i32_u", [I32], F32),
  (F32ConvertI64S, 0xb4, "f32.convert_i64_s", [I64], F32),
  (F32ConvertI64U, 0xb5, "f32.convert_i64_u", [I64], F32),
  (F32DemoteF64, 0xb6, "f32.demote_f64", [F64], F32),
  (F64ConvertI32S, 0xb7, "f64.convert_i32_s", [I32], F64),
  (F64ConvertI32U, 0xb8, "f64.convert_i32_u", [I32], F64),
  (F64ConvertI64S, 0xb9, "f64.convert_i64_s", [I64], F64),
  (F64ConvertI64U, 0xba, "f64.convert_i64_u", [I64], F64),
  (F64PromoteF32, 0xbb, "f64.promote_f32", [F32], F64),
  (I32ReinterpretF32, 0xbc, "i32.reinterpret_f32", [F32], I32),
  (I64ReinterpretF64, 0xbd, "i64.reinterpret_f64", [F64], I64),
  (F32ReinterpretI32, 0xbe, "f32.reinterpret_i32", [I32], F32),
  (F64ReinterpretI64, 0xbf, "f64.reinterpret_i64", [I64], F64),
  (I32Extend8S, 0xc0, "i32.extend8_s", [I32], I32),
  (I32Extend16S, 0xc1, "i32.extend16_s", [I32], I32),
  (I64Extend8S, 0xc2, "i64.extend8_s", [I64], I64),
  (I64Extend16S, 0xc3, "i64.extend16_s", [I64], I64),
  (I64Extend32S, 0xc4, "i64.extend32_s", [I64], I64)
  ]

numeric :: Instruction -> Maybe (Word8, Text, [ValueType], ValueType)
numeric = flip M.lookup metadata
  where metadata = M.fromList [(op,(code,name,args,r)) | (op,code,name,args,r) <- operators]

byCode :: M.Map Word8 Instruction
byCode = M.fromList [(code,op) | (op,code,_,_,_) <- operators]

byName :: M.Map Text Instruction
byName = M.fromList [(name,op) | (op,_,name,_,_) <- operators]

-- | Mnemonic, stack value type and maximum alignment exponent.
accessInfo :: Access -> (Text, ValueType, Word32)
accessInfo a = case a of
  Load32 -> ("i32.load", I32, 2)
  Load64 -> ("i64.load", I64, 3)
  LoadF32 -> ("f32.load", F32, 2)
  LoadF64 -> ("f64.load", F64, 3)
  Load8S -> ("i32.load8_s", I32, 0)
  Load8U -> ("i32.load8_u", I32, 0)
  Load16S -> ("i32.load16_s", I32, 1)
  Load16U -> ("i32.load16_u", I32, 1)
  Load64_8S -> ("i64.load8_s", I64, 0)
  Load64_8U -> ("i64.load8_u", I64, 0)
  Load64_16S -> ("i64.load16_s", I64, 1)
  Load64_16U -> ("i64.load16_u", I64, 1)
  Load64_32S -> ("i64.load32_s", I64, 2)
  Load64_32U -> ("i64.load32_u", I64, 2)
  Store32 -> ("i32.store", I32, 2)
  Store64 -> ("i64.store", I64, 3)
  StoreF32 -> ("f32.store", F32, 2)
  StoreF64 -> ("f64.store", F64, 3)
  Store8 -> ("i32.store8", I32, 0)
  Store16 -> ("i32.store16", I32, 1)
  Store64_8 -> ("i64.store8", I64, 0)
  Store64_16 -> ("i64.store16", I64, 1)
  Store64_32 -> ("i64.store32", I64, 2)
