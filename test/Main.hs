{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Monad (unless)
import Language.WebAssembly.AST
import Language.WebAssembly.Binary (encode)
import qualified Data.ByteString as B
import Language.WebAssembly.Validate

assert :: String -> Bool -> IO ()
assert label ok = unless ok (fail label)

add :: Module
add = Module [] [Function (Signature [I32,I32] (Just I32)) []
  [LocalGet (LocalIdx 0), LocalGet (LocalIdx 1), I32Add]] [Export "add" (FuncIdx 0)]

main :: IO ()
main = do
  assert "add" (fmap toModule (validate add) == Right add)
  let f = FuncIdx 0
      check ops = validate (Module [] [Function (Signature [] Nothing) [] ops] [])
      bad ops e = assert (show ops) (check ops == Left e)
  bad [I32Add] (At f 0 Underflow)
  bad [Drop] (At f 0 Underflow)
  bad [I32Const 1,I64Const 0,I32Add] (At f 2 (Mismatch I32 I64))
  bad [LocalGet (LocalIdx 0)] (At f 0 (UnknownLocal (LocalIdx 0)))
  bad [Call (FuncIdx 1)] (At f 0 (UnknownFunction (FuncIdx 1)))
  bad [I32Const 1] (WrongResult f [] [I32])
  assert "unknown export" (validate (Module [] [] [Export "x" f]) == Left (UnknownExport "x" f))
  assert "duplicate" (validate (Module [Import "a" "b" (Signature [] Nothing)] []
    [Export "x" f,Export "x" f]) == Left (DuplicateExport "x"))
  putStrLn "Validation checks passed"
  checked <- either (fail . show) pure (validate add)
  assert "WABT add golden" (encode checked == B.pack
    [0,97,115,109,1,0,0,0,1,7,1,96,2,127,127,1,127,3,2,1,0,7,7,1,3,97,100,100,0,0,
     10,9,1,7,0,32,0,32,1,106,11])
