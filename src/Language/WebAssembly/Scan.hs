{-# LANGUAGE OverloadedStrings #-}
-- | Canonical checked scan and a conservative SIMD rewrite. The three
-- parameters are state, signed count and unsigned byte offset.
module Language.WebAssembly.Scan (scanPrefix, vectorizeScans, fastForward) where

import Data.Bits (shiftR)
import Data.Int (Int32)
import qualified Data.Sequence as Seq
import Language.WebAssembly.AST

state, count, ptr :: LocalIdx
state = LocalIdx 0
count = LocalIdx 1
ptr = LocalIdx 2

scanPrefix :: [Instruction]
scanPrefix =
  [ LocalGet count, I32Const 0, I32LeS
  , If Nothing [LocalGet state,Return] []
  -- Widen before checking the entire slice so neither sum nor product wraps.
  , LocalGet ptr, I64ExtendI32U, LocalGet count, I64ExtendI32U
  , I64Const 4, I64Mul, I64Add
  , MemorySize, I64ExtendI32U, I64Const 65536, I64Mul
  , I64GtU, If Nothing [Unreachable] []
  ]

vectorizeScans :: Module -> Module
vectorizeScans (ModuleWith r imports fs exports) =
  ModuleWith r imports (map change fs) exports
  where
    defs = Seq.fromList fs
    change (Function sig [] body)
      | sig == FunctionType [I32,I32,I32] [I32]
      , (prefix,[loop@(Loop Nothing ops),LocalGet result]) <- splitAt (length scanPrefix) body
      , prefix == scanPrefix, result == state
      , LocalGet _ : LocalGet _ : Call i@(FuncIdx k) : _ <- ops
      , ops == scalar i
      , Just (Function (FunctionType [I32] [I32]) [] step)
          <- Seq.lookup (fromIntegral k - length imports) defs
      , Just (factor,delta) <- affine step =
          Function sig [V128] (prefix ++ (if factor == 1 then vectorPart delta else affinePart factor delta) ++
            [LocalGet count, If Nothing [loop] [], LocalGet state])
    change f = f
    scalar i =
      [ LocalGet ptr, LocalGet state, Call i, LocalTee state, Access Store32 (MemArg 2 0)
      , LocalGet ptr, I32Const 4, I32Add, LocalSet ptr
      , LocalGet count, I32Const 1, I32Sub, LocalTee count, BrIf (LabelIdx 0)
      ]

-- Seed [x-3d, x-2d, x-d, x]. Advance by 4d before each store.
-- Only the proven pure step is replaced. The prefix guarantees
-- every 16-byte store is in bounds, including unaligned destinations.
vectorPart :: Int32 -> [Instruction]
vectorPart delta =
  [ LocalGet count, I32Const 4, I32GeU
  , If Nothing
      [ LocalGet state, Simd "i32x4.splat" Nothing []
      , constant [-3*delta,-2*delta,-delta,0], add, LocalSet lanes
      , Loop Nothing
          [ LocalGet ptr, LocalGet lanes, constant (replicate 4 (4*delta)), add
          , LocalTee lanes, Simd "v128.store" (Just (MemArg 2 0)) []
          , LocalGet ptr, I32Const 16, I32Add, LocalSet ptr
          , LocalGet count, I32Const 4, I32Sub, LocalTee count
          , I32Const 4, I32GeU, BrIf (LabelIdx 0)
          ]
      , LocalGet lanes, Simd "i32x4.extract_lane" Nothing [3], LocalSet state
      ] []
  ]
  where
    lanes = LocalIdx 3
    add = Simd "i32x4.add" Nothing []

constant :: [Int32] -> Instruction
constant xs = Simd "v128.const" Nothing [fromIntegral (shiftR x n) | x<-xs, n<-[0,8,16,24]]

-- For f(x) = ax+b, seed lanes with f^1 through f^4. Applying f^4
-- independently to each lane advances the whole vector by four steps.
-- This also works for even and zero multipliers (no inverse required).
affinePart :: Int32 -> Int32 -> [Instruction]
affinePart a b =
  [ LocalGet count, I32Const 4, I32GeU
  , If Nothing
      [ LocalGet state, Simd "i32x4.splat" Nothing []
      , constant [a,a2,a3,a4], mul, constant [b,b2,b3,b4], add, LocalSet lanes
      , Loop Nothing
          [ LocalGet ptr, LocalGet lanes, Simd "v128.store" (Just (MemArg 2 0)) []
          , LocalGet ptr, I32Const 16, I32Add, LocalSet ptr
          , LocalGet count, I32Const 4, I32Sub, LocalTee count
          , I32Const 4, I32GeU
          , If Nothing
              [ LocalGet lanes, constant (replicate 4 a4), mul
              , constant (replicate 4 b4), add, LocalSet lanes, Br (LabelIdx 1)
              ] []
          ]
      , LocalGet lanes, Simd "i32x4.extract_lane" Nothing [3], LocalSet state
      ] []
  ]
  where
    lanes = LocalIdx 3
    mul = Simd "i32x4.mul" Nothing []
    add = Simd "i32x4.add" Nothing []
    a2 = a*a
    a3 = a2*a
    a4 = a3*a
    b2 = b*a+b
    b3 = b2*a+b
    b4 = b3*a+b

affine :: [Instruction] -> Maybe (Int32,Int32)
-- Symbolically compose only total operations with constant operands.
affine (LocalGet (LocalIdx 0):rest) = go 1 0 rest
  where
    go a b [] = Just (a,b)
    go a b (I32Const n:I32Add:xs) = go a (b+n) xs
    go a b (I32Const n:I32Sub:xs) = go a (b-n) xs
    go a b (I32Const n:I32Mul:xs) = go (a*n) (b*n) xs
    go _ _ _ = Nothing
affine _ = Nothing

-- | An exact iterateI32 with a proven pure affine update. Requiring a
-- self tail call excludes lookalike wrappers that delegate to other code.
fastForward :: Module -> Module
fastForward (ModuleWith r imports fs exports) =
  ModuleWith r imports (zipWith change [fromIntegral imported ..] fs) exports
  where
    imported = length imports
    defs = Seq.fromList fs
    change self (Function sig [] body)
      | sig == FunctionType [I32,I32] [I32]
      , [LocalGet n,I32Const 0,I32LeS,If (Just I32) [LocalGet x] more] <- body
      , n == count, x == state
      , [LocalGet y,Call (FuncIdx i),LocalGet m,I32Const 1,I32Sub,ReturnCall target] <- more
      , y == state, m == count, target == FuncIdx self
      , Just (Function (FunctionType [I32] [I32]) [] step) <- Seq.lookup (fromIntegral i - imported) defs
      , Just (a,b) <- affine step =
          let (locals,positive) = advance a b
          in Function sig locals [LocalGet count,I32Const 0,I32LeS,
                                  If (Just I32) [LocalGet state] positive]
    change _ f = f

-- Compose powers of the update modulo 2^32, consuming one count bit
-- per iteration. No division, including for non-invertible multipliers.
advance :: Int32 -> Int32 -> ([ValueType],[Instruction])
advance 0 b = ([],[I32Const b])
advance 1 b = ([],[LocalGet state,LocalGet count,I32Const b,I32Mul,I32Add])
advance a b =
  ([I32,I32],
   [ I32Const a,LocalSet scale,I32Const b,LocalSet offset
   , Loop Nothing
       [ LocalGet count,I32Const 1,I32And
       , If Nothing [LocalGet state,LocalGet scale,I32Mul,LocalGet offset,I32Add,LocalSet state] []
       , LocalGet offset,LocalGet scale,I32Const 1,I32Add,I32Mul,LocalSet offset
       , LocalGet scale,LocalGet scale,I32Mul,LocalSet scale
       , LocalGet count,I32Const 1,I32ShrU,LocalTee count,BrIf (LabelIdx 0) ]
   , LocalGet state ])
  where
    scale = LocalIdx 2
    offset = LocalIdx 3
