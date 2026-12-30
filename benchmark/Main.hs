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

-- Two adjacent arrays of 524288 i32s. Both implementations use wrapping
-- arithmetic and accept non-multiples of four. The SIMD loop consumes
-- four values per iteration and the scalar loop handles the remainder.
dotModule :: Module
dotModule =
  ModuleWith
    emptyResources {memory = Just (Limits 64 Nothing)}
    []
    [dot False, dot True]
    [ExportMemory "memory", Export "scalar" (FuncIdx 0), Export "vector" (FuncIdx 1)]
  where
    dot vector =
      Function
        (FunctionType [I32] [I32])
        ([I32] ++ [V128 | vector])
        ((if vector then loop 4 2 vectorOps ++ reduce else []) ++ loop 1 1 scalarOps ++ [get 1])
    get = LocalGet . LocalIdx
    loop stride acc ops =
      [ Block
          Nothing
          [ Loop
              Nothing
              ( [ get 0,
                  I32Const stride,
                  I32LtU,
                  BrIf (LabelIdx 1),
                  get 0,
                  I32Const stride,
                  I32Sub,
                  LocalSet (LocalIdx 0),
                  get acc
                ]
                  ++ ops
                  ++ [LocalSet (LocalIdx acc), Br (LabelIdx 0)]
              )
          ]
      ]
    addr = [get 0, I32Const 2, I32Shl]
    loadBoth load = concat [addr ++ [load off] | off <- [0, 2097152]]
    scalarOps = loadBoth (Access Load32 . MemArg 2) ++ [I32Mul, I32Add]
    vectorOps =
      loadBoth (\off -> Simd "v128.load" (Just (MemArg 2 off)) [])
        ++ [Simd "i32x4.mul" Nothing [], Simd "i32x4.add" Nothing []]
    reduce = [I32Const 0] ++ concat [[get 2, Simd "i32x4.extract_lane" Nothing [i], I32Add] | i <- [0 .. 3]] ++ [LocalSet (LocalIdx 1)]

main :: IO ()
main = do
  dots <- either (fail . show) pure (validate dotModule)
  B.writeFile "benchmark/dot.wasm" (encode dots)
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
