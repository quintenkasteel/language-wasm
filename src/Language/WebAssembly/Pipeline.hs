{-# LANGUAGE OverloadedStrings #-}
-- | First-order, pure collection operations. Each concrete use of the
-- same polymorphic pipeline lowers to one unboxed native loop.
module Language.WebAssembly.Pipeline
  ( Stage(..), Reduction(..), Packed, foldPacked, foldPackedSIMD, foldField
  , Collection(..), fuse, Column(..), Layout, layout, strideBytes, columnOffset, foldColumn ) where

import Control.Monad (foldM, guard)
import qualified Data.Map.Strict as M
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
foldPacked name witness = kernel False name witness Nothing

-- | Read one field of a fixed-width record without materializing a
-- projected collection. Width and zero-based field are in elements.
foldField :: Packed a => Text -> a -> Word32 -> Word32 -> [Stage a] -> Reduction -> Maybe Procedure
foldField name witness width field stages reduction
  | field >= width || width > maxBound `div` bytes = Nothing
  | otherwise = Just (kernel False name witness (Just (access,alignment,width*bytes,field*bytes)) stages reduction)
  where (access,alignment,bytes) = storage witness

-- | Vectorize contiguous integer pipelines, preserving the scalar ABI.
-- A full vector is loaded only if all of its lanes are within the slice.
foldPackedSIMD :: Packed a => Text -> a -> [Stage a] -> Reduction -> Procedure
foldPackedSIMD name witness = kernel True name witness Nothing

kernel :: Packed a => Bool -> Text -> a -> Maybe (Access,Word32,Word32,Word32) -> [Stage a] -> Reduction -> Procedure
kernel vector name witness custom stages reduction =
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
        ([Get "ptr", Emit (Access load (MemArg align offset)), Set "x"]
         ++ concat operations ++ reduceRow ++
        [ Get "ptr", Emit (I32Const (fromIntegral stride)), Emit I32Add, Set "ptr"
        , Get "count", Emit (I32Const 1), Emit I32Sub, Tee "count", JumpIf "row"
        ])
    , Get "acc" ]
  where
    locals = [("x",ty)] ++ [("keep",I32) | filtered] ++
      [ (key,V128) | vector, key <- ["lanes","values"] ] ++ [("mask",V128) | vector && filtered && reduction == Product]
    (ty,add,mul,mask,xorOp,gt,lt,eq) = case literal witness of
      I64Const _ -> (I64,I64Add,I64Mul,I64And,I64Xor,I64GtS,I64LtS,I64Eq)
      _ -> (I32,I32Add,I32Mul,I32And,I32Xor,I32GtS,I32LtS,I32Eq)
    (load,align,stride,offset) = case custom of
      Just description -> description
      Nothing -> let (access,a,n) = storage witness in (access,a,n,0)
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

storage :: Packed a => a -> (Access,Word32,Word32)
storage witness = case literal witness of
  I64Const _ -> (Load64,3,8)
  _ -> (Load32,2,4)

-- | Last application is outermost. Fuse only total, first-order callbacks
-- with no captures or observable effects. Nothing requests ordinary lowering.
data Collection = Input | MapEach Procedure Collection | FilterEach Procedure Collection
  deriving (Eq,Show)

fuse :: Bool -> Text -> Collection -> Procedure -> Maybe Procedure
fuse vector name source (Procedure _ [(a,t),(b,u)] (Just r) [] body) = do
  guard (a /= b && t == u && t == r)
  [Get x,Get y,Emit op] <- pure (map strip body)
  guard ((x,y) == (a,b) || (x,y) == (b,a))
  case t of
    I32 -> lower (0::Int32) i32 [I32Add,I32Mul,I32And,I32GtS,I32LtS,I32Eq,I32Xor] op
    I64 -> lower (0::Int64) i64 [I64Add,I64Mul,I64And,I64GtS,I64LtS,I64Eq,I64Xor] op
    _ -> Nothing
  where
    strip (Located _ s) = strip s
    strip s = s
    i32 (I32Const n) = Just n
    i32 _ = Nothing
    i64 (I64Const n) = Just n
    i64 _ = Nothing
    lower witness parse [add,mul,mask,gt,lt,eq,xorOp] op = do
      reduction <- lookup op [(add,Sum),(mul,Product),(xorOp,BitXor)]
      stages <- collect source []
      pure ((if vector then foldPackedSIMD else foldPacked) name witness stages reduction)
      where
        collect Input acc = Just acc
        collect (MapEach p xs) acc = callback False p xs acc
        collect (FilterEach p xs) acc = callback True p xs acc
        callback predicate (Procedure _ [(key,arg)] out [] ss) xs acc = do
          guard (arg == t && out == Just (if predicate then I32 else t))
          Get k:ops <- pure (map strip ss)
          guard (key == k)
          stages <- decode predicate ops
          collect xs (stages ++ acc)
        callback _ _ _ _ = Nothing
        decode False [] = Just []
        decode True [Emit c,Emit cmp] = do
          f <- lookup cmp [(gt,KeepAbove),(lt,KeepBelow),(eq,KeepEqual)]
          pure . f <$> parse c
        decode predicated (Emit c:Emit binary:rest) = do
          f <- lookup binary [(add,AddBy),(mul,MultiplyBy),(mask,MaskBy)]
          (:) <$> (f <$> parse c) <*> decode predicated rest
        decode _ _ = Nothing
    lower _ _ _ _ = Nothing
fuse _ _ _ _ = Nothing

-- | Integer columns in a memory32 array of records. Narrow values extend
-- to i32 with the specified signedness. The layout constructor is private.
data Column = Signed8 | Unsigned8 | Signed16 | Unsigned16 | Word32Field | Word64Field
  deriving (Eq,Show)
data Layout = Layout { strideBytes :: Word32, columns :: M.Map Text (Column,Word32) }
  deriving (Eq,Show)

columnOffset :: Layout -> Text -> Maybe Word32
columnOffset l key = snd <$> M.lookup key (columns l)

column :: Column -> (Access,Word32)
column Signed8 = (Load8S,0)
column Unsigned8 = (Load8U,0)
column Signed16 = (Load16S,1)
column Unsigned16 = (Load16U,1)
column Word32Field = (Load32,2)
column Word64Field = (Load64,3)

-- | True packs fields without padding. False aligns each field and rounds
-- the stride to the largest alignment, preserving declaration order.
layout :: Bool -> [(Text,Column)] -> Maybe Layout
layout packed fields = do
  (end,alignment,byName) <- foldM place (0,1,M.empty) fields
  let size = pad end alignment
  guard (size > 0 && size <= toInteger (maxBound::Word32))
  pure (Layout (fromInteger size) byName)
  where
    pad n a = ((n+a-1) `div` a)*a
    place (n,largest,byName) (key,c) = do
      guard (M.notMember key byName)
      let bytes = 2 ^ snd (column c)
          a = if packed then 1 else bytes
          pos = pad n a
      pure (pos+bytes,max largest a,M.insert key (c,fromInteger pos) byName)

foldColumn :: Packed a => Text -> a -> Layout -> Text -> [Stage a] -> Reduction -> Maybe Procedure
foldColumn name witness l key stages reduction = do
  (c,offset) <- M.lookup key (columns l)
  let (access,alignment) = column c
      (base,_,_) = storage witness
      stride = strideBytes l
      hint = if offset `mod` (2^alignment) == 0 && stride `mod` (2^alignment) == 0
             then alignment else 0
  guard ((base == Load64) == (c == Word64Field))
  pure (kernel False name witness (Just (access,hint,stride,offset)) stages reduction)
