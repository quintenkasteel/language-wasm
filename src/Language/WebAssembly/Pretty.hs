{-# LANGUAGE OverloadedStrings #-}
module Language.WebAssembly.Pretty (renderWat, floating) where

import qualified Data.ByteString as B
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as UTF8
import Language.WebAssembly.AST
import Language.WebAssembly.Numeric (numeric, accessInfo)
import GHC.Float (castWord32ToFloat, castWord64ToDouble)
import Data.Bits ((.&.))
import Language.WebAssembly.Validate (ValidatedModule, toModule)
import Numeric (showHex)

number :: Show a => a -> Text
number = T.pack . show

-- Escape arbitrary names as UTF-8 bytes, including embedded NULs.
quoted :: Text -> Text
quoted name = "\"" <> T.concatMap escape (UTF8.decodeLatin1 (UTF8.encodeUtf8 name)) <> "\""
  where
    escape c
      | c >= ' ' && c <= '~' && c /= '"' && c /= '\\' = T.singleton c
      | otherwise = "\\" <> T.justifyRight 2 '0' (T.pack (showHex (fromEnum c) ""))

types :: Text -> [ValueType] -> Text
types _ [] = ""
types tag ts = " (" <> T.unwords (tag : map value ts) <> ")"
  where
    value = valueName

valueName :: ValueType -> Text
valueName (Ref n (TypeIdx i)) = (if n == Nullable then "(ref null " else "(ref ") <> number i <> ")"
valueName FuncRef = "funcref"
valueName ExternRef = "externref"
valueName t = T.toLower (number t)

composite :: Composite -> Text
composite c = "(type (" <> desc <> "))"
  where
    desc = case c of
      Struct fs -> "struct" <> foldMap (\f -> " (field " <> field f <> ")") fs
      Array f -> "array " <> field f
      FuncType s -> "func" <> signature s
    field (Field t False) = valueName t
    field (Field t True) = "(mut " <> valueName t <> ")"

signature :: Signature -> Text
signature (FunctionType ps rs) = types "param" ps <> types "result" rs

-- | Print flat WAT with numeric indices, independent of debug names.
renderWat :: ValidatedModule -> Text
renderWat checked = "(module" <> groupTypes <> foldMap imp imports <> resources <> foldMap fun functions
  <> foldMap export exports <> initial <> ")\n"
  where
    ModuleWith res imports functions exports = toModule checked
    limits (Limits lo hi) = number lo <> foldMap ((" " <>) . number) hi
    explicit = recTypes res
    groupTypes = if null explicit then "" else "\n  (rec " <> T.unwords (map composite explicit) <> ")"
    typeUse s = foldMap (\(i,c) -> if c == FuncType s then " (type " <> number i <> ")" else "")
      (zip [0::Int ..] explicit)
    resources = foldMap (\l -> "\n  (table " <> limits l <> " funcref)") (table res)
      <> foldMap (\l -> "\n  (memory " <> limits l <> ")") (memory res)
      <> foldMap global (globals res)
    global (Global t mutable initOp) =
      let ty = valueName t
          spec = if mutable then "(mut " <> ty <> ")" else ty
      in "\n  (global " <> spec <> " (" <> instruction initOp <> "))"
    func (FuncIdx i) = number i
    offset n = " (i32.const " <> number n <> ")"
    initial = foldMap (\i -> "\n  (start " <> func i <> ")") (start res)
      <> (if null (declaredFunctions res) then "" else "\n  (elem declare func " <> T.unwords (map func (declaredFunctions res)) <> ")")
      <> foldMap (\(n,fs) -> "\n  (elem" <> offset n <> " func" <> foldMap ((" " <>) . func) fs <> ")") (elements res)
      <> foldMap (\(n,bs) -> "\n  (data" <> offset n <> " \"" <> T.concat (map hex (B.unpack bs)) <> "\")") (segments res)
    hex b = "\\" <> T.justifyRight 2 '0' (T.pack (showHex b ""))
    imp (Import m n s) = "\n  (import " <> quoted m <> " " <> quoted n
      <> " (func" <> typeUse s <> signature s <> "))"
    fun (Function s locals ops) = "\n  (func" <> typeUse s <> signature s <> types "local" locals
      <> foldMap (("\n    " <>) . instruction) ops <> ")"
    export (Export n (FuncIdx i)) = "\n  (export " <> quoted n <> " (func " <> number i <> "))"

    export (ExportMemory n) = "\n  (export " <> quoted n <> " (memory 0))"
    export (ExportTable n) = "\n  (export " <> quoted n <> " (table 0))"
    export (ExportGlobal n (GlobalIdx i)) = "\n  (export " <> quoted n <> " (global " <> number i <> "))"

instruction :: Instruction -> Text
instruction op = case op of
  Simd name arg bytes -> name
    <> foldMap (\(MemArg align off) -> " offset=" <> number off <> " align=" <> number ((2::Int)^align)) arg
    <> (if name == "v128.const" then " i8x16" else "")
    <> foldMap ((" " <>) . number) bytes
  RefNull i -> "ref.null " <> tid i
  RefFunc (FuncIdx i) -> "ref.func " <> number i
  RefIsNull -> "ref.is_null"
  RefAsNonNull -> "ref.as_non_null"
  CallRef i -> "call_ref " <> tid i
  ReturnCallRef i -> "return_call_ref " <> tid i
  StructNew i -> "struct.new " <> tid i
  StructNewDefault i -> "struct.new_default " <> tid i
  StructGet i j -> "struct.get " <> tid i <> " " <> number j
  StructSet i j -> "struct.set " <> tid i <> " " <> number j
  ArrayNewFixed i n -> "array.new_fixed " <> tid i <> " " <> number n
  ArrayCopy dst src -> "array.copy " <> tid dst <> " " <> tid src
  ArrayNew i -> "array.new " <> tid i
  ArrayNewDefault i -> "array.new_default " <> tid i
  ArrayGet i -> "array.get " <> tid i
  ArraySet i -> "array.set " <> tid i
  ArrayLen -> "array.len"
  CallIndirect s -> "call_indirect" <> signature s
  GlobalGet (GlobalIdx i) -> "global.get " <> number i
  GlobalSet (GlobalIdx i) -> "global.set " <> number i
  Access a (MemArg align off) -> let (n,_,_) = accessInfo a in
    n <> " offset=" <> number off <> " align=" <> number ((2::Int)^align)
  MemorySize -> "memory.size"
  MemoryGrow -> "memory.grow"
  MemoryCopy -> "memory.copy"
  MemoryFill -> "memory.fill"
  Call (FuncIdx i) -> "call " <> number i
  Drop -> "drop"
  LocalGet (LocalIdx i) -> "local.get " <> number i
  LocalSet (LocalIdx i) -> "local.set " <> number i
  LocalTee (LocalIdx i) -> "local.tee " <> number i
  I32Const x -> "i32.const " <> number x
  I64Const x -> "i64.const " <> number x
  F32Const x -> "f32.const " <> floating (castWord32ToFloat x) (toInteger x) 0x7fffff
  F64Const x -> "f64.const " <> floating (castWord64ToDouble x) (toInteger x) 0xfffffffffffff
  Nop -> "nop"
  Unreachable -> "unreachable"
  Return -> "return"
  ReturnCall (FuncIdx i) -> "return_call " <> number i
  Select -> "select"
  BlockSig t xs -> "block" <> result t <> nested xs <> "\n    end"
  LoopSig t xs -> "loop" <> result t <> nested xs <> "\n    end"
  IfSig t xs ys -> "if" <> result t <> nested xs
    <> (if null ys then "" else "\n    else" <> nested ys) <> "\n    end"
  Br i -> "br " <> label i
  BrIf i -> "br_if " <> label i
  BrTable ls l -> "br_table " <> T.unwords (map label (ls ++ [l]))
  _ -> case numeric op of
    Just (_,name,_,_) -> name
    Nothing -> error "unvalidated instruction"
  where
    tid (TypeIdx i) = number i
    label (LabelIdx n) = number n
    result = signature
    nested = foldMap (("\n      " <>) . T.replace "\n" "\n  " . instruction)

floating :: (RealFloat a, Show a) => a -> Integer -> Integer -> Text
floating x bits mask
  | isNaN x = (if bits >= sign then "-" else "")
    <> "nan:0x" <> T.pack (showHex (bits .&. mask) "")
  | isInfinite x = if x < 0 then "-inf" else "inf"
  | otherwise = number x
  where sign = if mask == 0x7fffff then 0x80000000 else 0x8000000000000000
