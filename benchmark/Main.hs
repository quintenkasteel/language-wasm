{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as UTF8
import Language.WebAssembly
import qualified Language.WebAssembly.Core as Core
import qualified Language.WebAssembly.Core.AST as W
import Language.WebAssembly.JavaScript (manifest)

kernels :: Module
kernels =
  ModuleWith
    emptyResources {memory = Just (Limits 64 Nothing)}
    []
    [ Function (FunctionType [I32] [I32]) [] step,
      Function
        (FunctionType [I32, I32] [I32])
        []
        [ Block
            Nothing
            [ Loop
                Nothing
                ( [get 1, I32Eqz, BrIf (LabelIdx 1)]
                    ++ step
                    ++ [set 0, get 1, I32Const 1, I32Sub, set 1, Br (LabelIdx 0)]
                )
            ],
          get 0
        ],
      Function
        (FunctionType [I32] [F64])
        [F64, F64]
        [ Block
            Nothing
            [ Loop
                Nothing
                [ get 0,
                  I32Eqz,
                  BrIf (LabelIdx 1),
                  get 0,
                  I32Const 1,
                  I32Sub,
                  LocalTee (LocalIdx 0),
                  I32Const 3,
                  I32Shl,
                  Access LoadF64 (MemArg 3 0),
                  set 2,
                  get 1,
                  get 2,
                  get 2,
                  F64Mul,
                  F64Add,
                  set 1,
                  Br (LabelIdx 0)
                ]
            ],
          get 1
        ]
    ]
    [ExportMemory "memory", Export "step" (FuncIdx 0), Export "run0000" (FuncIdx 1), Export "squares" (FuncIdx 2)]
  where
    get = LocalGet . LocalIdx
    set = LocalSet . LocalIdx
    step = [get 0, I32Const 1664525, I32Mul, I32Const 1013904223, I32Add]

main :: IO ()
main = do
  v <- either (fail . show) pure (validate kernels >>= optimize)
  abi <- either (fail . show) pure (manifest v)
  core <- either (fail . show) pure (Core.fromBinary (encode v))
  let ast = Core.toAST core
      variant i = do
        let key = "run" <> T.justifyRight 4 '0' (T.pack (show i))
            rename ("run0000", k, j) = (key, k, j)
            rename e = e
        Core.coreBytes <$> Core.fromAST ast {W.exports = map rename (W.exports ast)}
  variants <- either (fail . show) pure (mapM variant [0 .. 649 :: Int])
  B.writeFile "benchmark/kernels.wasm" (Core.coreBytes core)
  B.writeFile "benchmark/variants.bin" (B.concat variants)
  B.writeFile "benchmark/abi.json" (UTF8.encodeUtf8 abi)
