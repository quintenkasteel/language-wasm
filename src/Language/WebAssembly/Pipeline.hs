{-# LANGUAGE OverloadedStrings #-}
-- | First-order, pure collection operations. Each concrete use of the
-- same polymorphic pipeline lowers to one unboxed native loop.
module Language.WebAssembly.Pipeline
  ( Stage(..), Reduction(..), Packed, foldPacked, foldPackedSIMD, foldField ) where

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
foldPacked name witness = kernel False name witness 1 0

-- | Read one field of a fixed-width record without materializing a
-- projected collection. Width and zero-based field are in elements.
foldField :: Packed a => Text -> a -> Word32 -> Word32 -> [Stage a] -> Reduction -> Maybe Procedure
foldField name witness width field stages reduction
  | field >= width || width > maxBound `div` 8 = Nothing
  | otherwise = Just (kernel False name witness width field stages reduction)

-- | Vectorize contiguous integer pipelines, preserving the scalar ABI.
-- A full vector is loaded only if all of its lanes are within the slice.
foldPackedSIMD :: Packed a => Text -> a -> [Stage a] -> Reduction -> Procedure
foldPackedSIMD name witness = kernel True name witness 1 0

kernel :: Packed a => Bool -> Text -> a -> Word32 -> Word32 -> [Stage a] -> Reduction -> Procedure
kernel vector name witness width field stages reduction =
  Procedure name [("acc",ty),("count",I32),("ptr",I32)] (Just ty) locals $
    [ Get "count", Emit (I32Const 0), Emit I32LeS
    , Choose Nothing [Get "acc",Emit Return] []
    -- Check the entire slice before entering the loop. The maximum stride
    -- and signed count keep the byte calculation inside unsigned i64.
    , Get "ptr", Emit I64ExtendI32U, Get "count", Emit I64ExtendI32U
    , Emit (I64Const (fromIntegral stride)), Emit I64Mul, Emit I64Add
    , Emit MemorySize, Emit I64ExtendI32U, Emit (I64Const 65536), Emit I64Mul
    , Emit I64GtU, Choose Nothing [Emit Unreachable] []
    ] ++ vectors ++
    [ Repeat "row" Nothing
        ([Get "ptr", Emit (Access load (MemArg align (field * bytes))), Set "x"]
         ++ concat operations ++ reduceRow ++
        [ Get "ptr", Emit (I32Const (fromIntegral stride)), Emit I32Add, Set "ptr"
        , Get "count", Emit (I32Const 1), Emit I32Sub, Tee "count", JumpIf "row"
        ])
    , Get "acc" ]
  where
    locals = [("x",ty)] ++ [("keep",I32) | filtered] ++
      [ (key,V128) | vector, key <- ["lanes","values"] ] ++ [("mask",V128) | vector && filtered && reduction == Product]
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
    (filtered,operations) = mapAccumL (stage False) False stages
    reduceRow = [Set "keep" | filtered] ++ [Get "acc", Get "x", Emit combine]
      ++ (if filtered then [Get "acc",Get "keep",Emit Select] else []) ++ [Set "acc"]

    lane = if ty == I32 then "i32x4." else "i64x2."
    lanes = if ty == I32 then 4 else 2
    simd op = Simd op Nothing []
    packed op = simd (lane <> op)
    stage wide prior s = case s of
      AddBy n -> update add (packed "add") n
      MultiplyBy n -> update mul (packed "mul") n
      MaskBy n -> update mask (simd "v128.and") n
      KeepAbove n -> keep gt (packed "gt_s") n
      KeepBelow n -> keep lt (packed "lt_s") n
      KeepEqual n -> keep eq (packed "eq") n
      where
        key = if wide then "values" else "x"
        apply op vec value = [Get key, Emit (literal value)] ++
          if wide then [Emit (packed "splat"),Emit vec] else [Emit op]
        update op vec n = (prior, apply op vec n ++ [Set key])
        keep op vec n = (True, apply op vec n ++
          [Emit (if wide then simd "v128.and" else I32And) | prior])

    -- Filtered lanes contribute the identity. For product, use bitselect
    -- to retain the old accumulator on rejected lanes. For sum and XOR,
    -- a zeroed input is sufficient.
    vectorOps = concat (snd (mapAccumL (stage True) False stages))
    identity = if reduction == Product then 1 else 0
    initial = if ty == I32 then I32Const identity else I64Const (fromIntegral identity)
    vectorCombine = case reduction of
      Sum -> packed "add"
      Product -> packed "mul"
      BitXor -> simd "v128.xor"
    vectorRow
      | filtered && reduction == Product =
          vectorOps ++ [Set "mask",Get "lanes",Get "values",Emit vectorCombine,Get "lanes",
                        Get "mask",Emit (simd "v128.bitselect"),Set "lanes"]
      | otherwise = [Get "lanes"] ++ vectorOps ++ [Get "values"] ++
          [Emit (simd "v128.and") | filtered] ++ [Emit vectorCombine,Set "lanes"]
    enough = [Get "count",Emit (I32Const lanes),Emit I32GeU]
    extract i = [Get "lanes",Emit (Simd (lane <> "extract_lane") Nothing [fromIntegral i]),Emit combine]
    vectors
      | not vector = []
      | otherwise = enough ++
          [ Choose Nothing
              ([ Emit initial,Emit (packed "splat"),Set "lanes"
               , Repeat "chunk" Nothing
                   ([Get "ptr", Emit (Simd "v128.load" (Just (MemArg align 0)) []), Set "values"]
                    ++ vectorRow ++
                    [ Get "ptr",Emit (I32Const 16),Emit I32Add,Set "ptr"
                    , Get "count",Emit (I32Const lanes),Emit I32Sub,Tee "count"
                    , Emit (I32Const lanes),Emit I32GeU,JumpIf "chunk" ])
               , Get "acc" ] ++ concatMap extract [0..lanes-1] ++
               [ Set "acc", Get "count", Emit I32Eqz, Choose Nothing [Get "acc", Emit Return] [] ]) [] ]
