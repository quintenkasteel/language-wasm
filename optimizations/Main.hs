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
      passes = [SpecializeGC,FoldIntegers,VectorizeScans,TailLoops]
  plain <- emitFile "plain" (compile workload)
  fast <- emitFile "fast" (compileWith passes workload)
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
workload = Program layout [] fs [(symbol f,symbol f) | f <- fs, symbol f /= "make"] [ExportMemory "memory"]
  where
    record = TypeIdx 0
    layout = emptyResources {memory = Just (Limits 128 Nothing),
                             recTypes = [Struct [Field I32 False,Field I32 False]]}
    unary name = Procedure name [("x",I32)] (Just I32) []
    step name a b = unary name [Get "x", Emit (I32Const a), Emit I32Mul, Emit (I32Const b), Emit I32Sub]
    stages :: Num a => [Stage a]
    stages = [MultiplyBy 3,AddBy 7,KeepAbove 0,MaskBy 65535,KeepBelow 50000]
    field = maybe (error "invalid example layout") id (foldField "field" (0::Int32) 2 1 stages Sum)
    mix = Get "x" : concat (replicate 4 [Emit (I32Const 31),Emit I32Mul,Emit (I32Const 19),Emit I32Xor])
    fs =
      [ step "next" 1664525 (-1013904223), scanI32 "scan" "next"
      , step "even" (-4) 7, scanI32 "negative" "even"
      , step "zero" 0 minBound, scanI32 "constant" "zero"
      , foldPacked "small" (0::Int32) stages Sum
      , foldPacked "wide" (0::Int64) stages Sum
      , foldPacked "product" (0::Int32) [KeepEqual 3] Product
      , foldPacked "xor" (0::Int64) [] BitXor
      , field
      , Procedure "make" [("x",I32)] (Just (Ref NonNull record)) []
          [Emit (I32Const 9),Get "x",Emit (StructNew record)]
      , unary "project" [Get "x",Invoke "make",Emit (StructGet record 1)]
      , unary "mix" mix, unary "cold" mix
      , unary "apply" [Get "x",Invoke "mix"], unary "rare" [Get "x",Invoke "cold"]
      , iterateI32 "repeat" "mix" ]
