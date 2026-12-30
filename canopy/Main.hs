{-# LANGUAGE OverloadedStrings #-}
-- A compiler-facing example: a closure with an i32 capture, a recursive
-- list and a tail-recursive fold. Only numbers cross the JavaScript ABI.
module Main where

import qualified Data.ByteString as B
import qualified Data.Text.IO as T
import Language.WebAssembly
import Language.WebAssembly.Compiler

main :: IO ()
main = do
  baseline <- either (fail . show) pure (compileWith [RemoveDeadCode,RemoveNops,FuseLocals,FoldIntegers] program)
  B.writeFile "canopy-baseline.wasm" (wasm baseline)
  out <- either (fail . show) pure (compileOptimized program)
  B.writeFile "canopy.wasm" (wasm out)
  T.putStr (wat out)
  let batched = program
        { procedures = procedures program ++ [iterateI32 "batch" "main"]
        , publicFunctions = publicFunctions program ++ [("batch","batch")]
        }
      emitBatch path passes = do
        artifact <- either (fail . show) pure (compileWith passes batched)
        B.writeFile path (wasm artifact)
      base = [RemoveDeadCode,RemoveNops,FuseLocals,SpecializeGC,FoldIntegers]
  emitBatch "canopy-tail.wasm" base
  emitBatch "canopy-loop.wasm" (base ++ [TailLoops])
  emitBatch "canopy-inline.wasm" (base ++ [TailLoops,InlineSmall,FuseLocals])

  let pureProgram = example False
      buffered = pureProgram
        { resources = (resources pureProgram){memory=Just (Limits 64 Nothing)}
        , procedures = procedures pureProgram ++ [scanI32 "scan" "main"]
        , publicFunctions = [("scan","scan")]
        , resourceExports = [ExportMemory "memory"]
        }
  scan <- either (fail . show) pure (compileWith (base ++ [InlineSmall,FuseLocals]) buffered)
  B.writeFile "canopy-scan.wasm" (wasm scan)
  vector <- either (fail . show) pure (compileWith (base ++ [VectorizeScans,InlineSmall,FuseLocals]) buffered)
  B.writeFile "canopy-vector.wasm" (wasm vector)

program :: Program
program = example True

example :: Bool -> Program
example report = Program layout [("report", Import "host" "report" (Signature [I32] Nothing)) | report]
  [entry,addCaptured,sumList] [("run","main")] []
  where
    closure = TypeIdx 0
    code = TypeIdx 1
    list = TypeIdx 2
    nullable = Ref Nullable
    layout = emptyResources {recTypes =
      [ Struct [Field I32 False, Field (Ref NonNull code) False]
      , FuncType (Signature [I32,I32] (Just I32))
      , Struct [Field I32 False, Field (nullable list) False]
      ]}
    entry = Procedure "main" [("x",I32)] (Just I32) [("f",nullable closure),("result",I32)]
      ([ Emit (I32Const 10), FunctionRef "addCaptured", Emit (StructNew closure), Set "f"
      , Get "f", Emit (StructGet closure 0), Get "x", Get "f", Emit (StructGet closure 1)
      , Emit (CallRef code)
      , Emit (I32Const 2), Emit (RefNull list), Emit (StructNew list), Emit (StructNew list)
      , Emit (I32Const 0), Invoke "sum"
      ] ++ if report then [Tee "result", Invoke "report", Get "result"] else [])
    addCaptured = Procedure "addCaptured" [("offset",I32),("x",I32)] (Just I32) []
      [Get "offset", Get "x", Emit I32Add]
    sumList = Procedure "sum" [("xs",nullable list),("acc",I32)] (Just I32) []
      [ Get "xs", Emit RefIsNull
      , Choose (Just I32) [Get "acc"]
          [ Get "xs", Emit (StructGet list 1), Get "acc", Get "xs"
          , Emit (StructGet list 0), Emit I32Add, TailInvoke "sum" ]
      ]
