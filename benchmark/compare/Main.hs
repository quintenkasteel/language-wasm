{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.ByteString as B
import Data.Int (Int32)
import Language.WebAssembly
import Language.WebAssembly.Compiler
import Language.WebAssembly.Pipeline
import System.Environment (getArgs)

main :: IO ()
main = do
  [mode,path] <- getArgs
  compiler <- case mode of
    "native" -> pure compileFast
    "release" -> pure compileRelease
    _ -> fail "expected native or release"
  artifact <- either (fail . show) pure (compiler kernels)
  B.writeFile path (wasm artifact)

kernels :: Program
kernels = Program emptyResources{memory=Just (Limits 32 Nothing)}
  [("observe",Import "host" "observe" (Signature [I32] Nothing))]
  [ mix,notify,iterateI32 "run" "mix",iterateI32 "report" "notify"
  , foldPackedSIMD "fold" (0::Int32) [MultiplyBy 3,AddBy 7,KeepAbove 0,MaskBy 65535,KeepBelow 50000] Sum ]
  [(name,name) | name <- ["mix","run","report","fold"]] [ExportMemory "memory"]
  where
    mix = Procedure "mix" [("x",I32)] (Just I32) []
      [Get "x", Emit (I32Const 31), Emit I32Mul, Emit (I32Const 19), Emit I32Xor]
    notify = Procedure "notify" [("x",I32)] (Just I32) []
      [Get "x",Invoke "mix",Tee "x",Invoke "observe",Get "x"]
