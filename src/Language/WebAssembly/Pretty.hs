{-# LANGUAGE OverloadedStrings #-}
module Language.WebAssembly.Pretty (renderWat) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as UTF8
import Language.WebAssembly.AST
import Language.WebAssembly.Numeric (numeric)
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
    value I32 = "i32"
    value I64 = "i64"
    value F32 = "f32"
    value F64 = "f64"

signature :: Signature -> Text
signature (Signature ps r) = types "param" ps <> types "result" (maybe [] pure r)

-- | Print flat WAT with numeric indices, independent of debug names.
renderWat :: ValidatedModule -> Text
renderWat checked = "(module" <> foldMap imp imports <> foldMap fun functions
  <> foldMap export exports <> ")\n"
  where
    Module imports functions exports = toModule checked
    imp (Import m n s) = "\n  (import " <> quoted m <> " " <> quoted n
      <> " (func" <> signature s <> "))"
    fun (Function s locals ops) = "\n  (func" <> signature s <> types "local" locals
      <> foldMap (("\n    " <>) . instruction) ops <> ")"
    export (Export n (FuncIdx i)) = "\n  (export " <> quoted n <> " (func " <> number i <> "))"

instruction :: Instruction -> Text
instruction op = case op of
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
  Block t xs -> "block" <> result t <> nested xs <> "\n    end"
  Loop t xs -> "loop" <> result t <> nested xs <> "\n    end"
  If t xs ys -> "if" <> result t <> nested xs
    <> (if null ys then "" else "\n    else" <> nested ys) <> "\n    end"
  Br i -> "br " <> label i
  BrIf i -> "br_if " <> label i
  BrTable ls l -> "br_table " <> T.unwords (map label (ls ++ [l]))
  _ -> case numeric op of
    Just (_,name,_,_) -> name
    Nothing -> error "unvalidated instruction"
  where
    label (LabelIdx n) = number n
    result = types "result" . maybe [] pure
    nested = foldMap (("\n      " <>) . T.replace "\n" "\n  " . instruction)

floating :: (RealFloat a, Show a) => a -> Integer -> Integer -> Text
floating x bits mask
  | isNaN x = (if bits >= sign then "-" else "")
    <> "nan:0x" <> T.pack (showHex (bits .&. mask) "")
  | isInfinite x = if x < 0 then "-inf" else "inf"
  | otherwise = number x
  where sign = if mask == 0x7fffff then 0x80000000 else 0x8000000000000000
