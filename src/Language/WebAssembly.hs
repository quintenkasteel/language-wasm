module Language.WebAssembly
  ( module Language.WebAssembly.AST
  , module Language.WebAssembly.Validate
  , module Language.WebAssembly.Build
  , encode, renderWat
  ) where

import Language.WebAssembly.AST
import Language.WebAssembly.Binary (encode)
import Language.WebAssembly.Build
import Language.WebAssembly.Pretty (renderWat)
import Language.WebAssembly.Validate
