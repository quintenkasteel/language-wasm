module Language.WebAssembly
  ( module Language.WebAssembly.AST
  , module Language.WebAssembly.Validate
  , module Language.WebAssembly.Build
  , module Language.WebAssembly.Parser
  , module Language.WebAssembly.Optimize
  , encode, decode, DecodeError (..), renderWat
  ) where

import Language.WebAssembly.AST
import Language.WebAssembly.Binary (encode, decode, DecodeError (..))
import Language.WebAssembly.Build
import Language.WebAssembly.Parser
import Language.WebAssembly.Optimize
import Language.WebAssembly.Pretty (renderWat)
import Language.WebAssembly.Validate
