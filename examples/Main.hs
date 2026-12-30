{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.ByteString as B
import qualified Data.Text.IO as T
import Language.WebAssembly

main :: IO ()
main = do
  let expr = Add (Get32 (LocalIdx 0)) (Get32 (LocalIdx 1))
  m <- either (fail . show) pure (buildModule [] [exported "add" [I32,I32] expr])
  B.writeFile "add.wasm" (encode m)
  T.putStr (renderWat m)
