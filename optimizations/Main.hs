{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Monad (unless)
import qualified Data.ByteString as B
import Data.Int (Int32, Int64)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Language.WebAssembly
import Language.WebAssembly.Compiler
import Language.WebAssembly.Pipeline
import Language.WebAssembly.Profile
import System.Process (readProcess)

main :: IO ()
main = do
  let emitFile name result = do
        a <- either (fail . show) pure result
        B.writeFile ("opt-" ++ name ++ ".wasm") (wasm a)
        pure a
      passes = [SpecializeGC,FoldIntegers,FastForward,VectorizeScans,TailLoops]
  plain <- emitFile "plain" (compile workload)
  fast <- emitFile "fast" (compileWith passes workload)
  _ <- emitFile "speed" (compileFast workload)
  _ <- emitFile "profile" (instrument workload)
  samples <- readProcess "node" ["optimizations/train.mjs"] ""
  let counts = M.fromList [(T.pack key,read n) | line <- lines samples, [key,n] <- [words line]]
  trained <- emitFile "hot" (compileHot passes 1000 counts workload)
  let body a key =
        let FuncIdx i = functionIndices a M.! key
            ModuleWith _ _ fs _ = toModule (validated a)
            Function _ _ ops = fs !! fromIntegral i
        in ops
      calls a f = any isCall (body a f)
      isCall (Call _) = True
      isCall _ = False
  unless (calls plain "project" && body fast "project" == [LocalGet (LocalIdx 0)]
          && calls fast "apply" && not (calls trained "apply") && calls trained "rare"
          && "i32x4.mul" `T.isInfixOf` wat fast
          && not ("profile:" `T.isInfixOf` wat trained))
    (fail "Expected allocation elimination, SIMD and selective hot inlining")
  unless (foldField "bad" (0::Int32) 2 2 [] Sum == Nothing) (fail "invalid projection")

workload :: Program
workload = Program storage [] fs [(symbol f,symbol f) | f <- fs, symbol f /= "make"] [ExportMemory "memory"]
  where
    record = TypeIdx 0
    storage = emptyResources {memory = Just (Limits 128 Nothing),
                             recTypes = [Struct [Field I32 False,Field I32 False]]}
    unary name = Procedure name [("x",I32)] (Just I32) []
    step name a b = unary name [Get "x", Emit (I32Const a), Emit I32Mul, Emit (I32Const b), Emit I32Sub]
    stages :: Num a => [Stage a]
    stages = [MultiplyBy 3,AddBy 7,KeepAbove 0,MaskBy 65535,KeepBelow 50000]
    field = maybe (error "invalid example layout") id $ do
      rows <- layout False [("key",Word32Field),("value",Word32Field)]
      foldColumn "field" (0::Int32) rows "value" stages Sum
    -- Keep the scalar reference hand-staged. The browser suite compares
    -- it with a vector loop inferred from separate native callbacks.
    callback key ops = unary key (Get "x" : map Emit ops)
    mapped = MapEach (callback "scale" [I32Const 3,I32Mul,I32Const 7,I32Add]) Input
    positive = FilterEach (callback "positive" [I32Const 0,I32GtS]) mapped
    masked = MapEach (callback "low" [I32Const 65535,I32And]) positive
    selected = FilterEach (callback "limit" [I32Const 50000,I32LtS]) masked
    reducer = Procedure "sum" [("a",I32),("b",I32)] (Just I32) []
      [Get "a",Get "b",Emit I32Add]
    mix = Get "x" : concat (replicate 4 [Emit (I32Const 31),Emit I32Mul,Emit (I32Const 19),Emit I32Xor])
    fs =
      [ step "next" 1664525 (-1013904223), scanI32 "scan" "next"
      , step "even" (-4) 7, scanI32 "negative" "even"
      , step "zero" 0 minBound, scanI32 "constant" "zero"
      , foldPacked "small" (0::Int32) stages Sum
      , foldPacked "wide" (0::Int64) stages Sum
      , foldPacked "product" (0::Int32) [KeepEqual 3] Product
      , foldPacked "xor" (0::Int64) [] BitXor
      , maybe (error "expected callback fusion") id (fuse True "smallV" selected reducer)
      , foldPackedSIMD "wideV" (0::Int64) stages Sum
      , foldPackedSIMD "productV" (0::Int32) [KeepEqual 3] Product
      , foldPackedSIMD "xorV" (0::Int64) [] BitXor
      , foldPackedSIMD "product64" (0::Int64) [KeepBelow 0,MaskBy 255,AddBy 1] Product
      , foldPackedSIMD "xor32" (0::Int32) [KeepAbove 0,AddBy 15] BitXor
      , iterateI32 "advance" "next", iterateI32 "advanceEven" "even"
      , iterateI32 "advanceZero" "zero", step "increment" 1 (-12), iterateI32 "advanceAdd" "increment"
      , Procedure "digest" [("h",I32),("value",I32)] (Just I32) []
          [Get "h",Emit (I32Const 31),Emit I32Mul,Get "value",Emit I32Add]
      , foldStepsI32 "summarize" "increment" "digest"
      , field
      , Procedure "make" [("x",I32)] (Just (Ref NonNull record)) []
          [Emit (I32Const 9),Get "x",Emit (StructNew record)]
      , unary "project" [Get "x",Invoke "make",Emit (StructGet record 1)]
      , unary "mix" mix, unary "cold" mix
      , unary "apply" [Get "x",Invoke "mix"], unary "rare" [Get "x",Invoke "cold"]
      , iterateI32 "repeat" "mix" ]
