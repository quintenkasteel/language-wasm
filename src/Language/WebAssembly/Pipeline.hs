{-# LANGUAGE OverloadedStrings #-}
-- | First-order, pure collection operations. Each concrete use of the
-- same polymorphic pipeline lowers to one unboxed native loop.
module Language.WebAssembly.Pipeline
  ( Stage(..), Reduction(..), Packed, foldPacked, foldField ) where

import Data.List (mapAccumL)
import Data.Int (Int32, Int64)
import Data.Text (Text)
import Data.Word (Word32)
import Language.WebAssembly.AST
import Language.WebAssembly.Compiler

data Stage a = AddBy a | MultiplyBy a | MaskBy a
             | KeepAbove a | KeepBelow a | KeepEqual a deriving (Eq,Show)
data Reduction = Sum | Product | BitXor deriving (Eq,Show)

class Packed a where
  literal :: a -> Instruction

instance Packed Int32 where literal = I32Const
instance Packed Int64 where literal = I64Const

-- | Argument order is initial accumulator, signed row count, byte offset.
-- The witness selects the element width even for a pipeline with no stages.
foldPacked :: Packed a => Text -> a -> [Stage a] -> Reduction -> Procedure
foldPacked name witness = kernel name witness 1 0

-- | Read one field of a fixed-width record without materializing a
-- projected collection. Width and zero-based field are in elements.
foldField :: Packed a => Text -> a -> Word32 -> Word32 -> [Stage a] -> Reduction -> Maybe Procedure
foldField name witness width field stages reduction
  | field >= width || width > maxBound `div` 8 = Nothing
  | otherwise = Just (kernel name witness width field stages reduction)

kernel :: Packed a => Text -> a -> Word32 -> Word32 -> [Stage a] -> Reduction -> Procedure
kernel name witness width field stages reduction =
  Procedure name [("acc",ty),("count",I32),("ptr",I32)] (Just ty) ([("x",ty)] ++ [("keep",I32) | filtered])
    [ Get "count", Emit (I32Const 0), Emit I32LeS
    , Choose Nothing [Get "acc",Emit Return] []
    -- Check the entire slice before entering the loop. The maximum stride
    -- and signed count keep the byte calculation inside unsigned i64.
    , Get "ptr", Emit I64ExtendI32U, Get "count", Emit I64ExtendI32U
    , Emit (I64Const (fromIntegral stride)), Emit I64Mul, Emit I64Add
    , Emit MemorySize, Emit I64ExtendI32U, Emit (I64Const 65536), Emit I64Mul
    , Emit I64GtU, Choose Nothing [Emit Unreachable] []
    , Repeat "row" Nothing
        ([Get "ptr", Emit (Access load (MemArg align (field * bytes))), Set "x"]
         ++ concat operations ++ reduceRow ++
        [ Get "ptr", Emit (I32Const (fromIntegral stride)), Emit I32Add, Set "ptr"
        , Get "count", Emit (I32Const 1), Emit I32Sub, Tee "count", JumpIf "row"
        ])
    , Get "acc" ]
  where
    (ty,load,align,bytes,add,mul,mask,xorOp,gt,lt,eq) = case literal witness of
      I64Const _ -> (I64,Load64,3,8,I64Add,I64Mul,I64And,I64Xor,I64GtS,I64LtS,I64Eq)
      _ -> (I32,Load32,2,4,I32Add,I32Mul,I32And,I32Xor,I32GtS,I32LtS,I32Eq)
    stride = bytes * width
    combine = case reduction of
      Sum -> add
      Product -> mul
      BitXor -> xorOp
    -- All stages are total. Compute the conjunction of the original
    -- predicates on the stack, then commit the reduction with select.
    (filtered,operations) = mapAccumL stage False stages
    reduceRow = [Set "keep" | filtered] ++ [Get "acc", Get "x", Emit combine]
      ++ (if filtered then [Get "acc",Get "keep",Emit Select] else []) ++ [Set "acc"]
    stage prior s = case s of
      AddBy n -> update add n
      MultiplyBy n -> update mul n
      MaskBy n -> update mask n
      KeepAbove n -> keep gt n
      KeepBelow n -> keep lt n
      KeepEqual n -> keep eq n
      where
        apply op value = [Get "x", Emit (literal value), Emit op]
        update op n = (prior, apply op n ++ [Set "x"])
        keep op n = (True, apply op n ++ [Emit I32And | prior])
