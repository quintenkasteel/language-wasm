{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
module Language.WebAssembly.Build
  ( Expr (..), compileExpr, exported, buildModule ) where

import Data.Int (Int32, Int64)
import Data.Text (Text)
import Language.WebAssembly.AST
import Language.WebAssembly.Validate

-- | Arithmetic operands must agree at compile time. Local references
-- are checked against the enclosing function signature by 'validate'.
data Expr (t :: ValueType) where
  Const32 :: Int32 -> Expr 'I32
  Const64 :: Int64 -> Expr 'I64
  Get32 :: LocalIdx -> Expr 'I32
  Get64 :: LocalIdx -> Expr 'I64
  Add :: Expr a -> Expr a -> Expr a
  Sub :: Expr a -> Expr a -> Expr a
  Mul :: Expr a -> Expr a -> Expr a

-- Keep the result type with the difference list to traverse the tree once.
lower :: Expr a -> (ValueType, [Instruction] -> [Instruction])
lower expr = case expr of
  Const32 x -> (I32, (I32Const x :))
  Const64 x -> (I64, (I64Const x :))
  Get32 i -> (I32, (LocalGet i :))
  Get64 i -> (I64, (LocalGet i :))
  Add l r -> binary I32Add I64Add l r
  Sub l r -> binary I32Sub I64Sub l r
  Mul l r -> binary I32Mul I64Mul l r
  where
    binary small large l r =
      let (t, left) = lower l
          (_, right) = lower r
          op = if t == I32 then small else large
      in (t, left . right . (op :))

compileExpr :: Expr a -> [Instruction]
compileExpr e = snd (lower e) []

exported :: Text -> [ValueType] -> Expr a -> (Text, Function)
exported name params expr =
  let (t, ops) = lower expr
  in (name, Function (Signature params (Just t)) [] (ops []))

-- | Export all definitions in order, accounting for imported functions.
buildModule :: [Import] -> [(Text, Function)] -> Either ValidationError ValidatedModule
buildModule imports named = validate (Module imports (map snd named) exports)
  where
    exports = zipWith Export (map fst named) (map FuncIdx [fromIntegral (length imports)..])
