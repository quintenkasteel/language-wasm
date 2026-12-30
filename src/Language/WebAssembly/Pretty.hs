{-# LANGUAGE OverloadedStrings #-}
module Language.WebAssembly.Pretty (renderWat) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as UTF8
import Language.WebAssembly.AST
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
  I32Add -> "i32.add"
  I32Sub -> "i32.sub"
  I32Mul -> "i32.mul"
  I64Add -> "i64.add"
  I64Sub -> "i64.sub"
  I64Mul -> "i64.mul"
