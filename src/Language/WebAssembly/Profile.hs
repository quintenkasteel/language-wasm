{-# LANGUAGE OverloadedStrings #-}
-- | Two builds from the same Program. Persist counts by symbol so that a
-- different order of functions cannot silently redirect profile entries.
module Language.WebAssembly.Profile (instrument, compileHot) where

import Language.WebAssembly.AST
import Language.WebAssembly.Binary (encodeNamed)
import Language.WebAssembly.Calls (inlineHot)
import Language.WebAssembly.Compiler
import Language.WebAssembly.Optimize (Pass(..), optimizeWith)
import Language.WebAssembly.Pretty (renderWat)
import Language.WebAssembly.Validate (validate, toModule)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import Data.Word (Word64)

-- | Export one i64 entry count per defined function, including recursion.
instrument :: Program -> Either LinkError Artifact
instrument p = do
  _ <- compile p
  let r = resources p
      fs = procedures p
      counters = zip (map GlobalIdx [fromIntegral (length (globals r))..]) fs
      tick (i,f) = f { statements =
        map Emit [GlobalGet i,I64Const 1,I64Add,GlobalSet i] ++ statements f }
      counter (i,f) = ExportGlobal ("profile:" <> symbol f) i
  compile p
    { resources = r {globals = globals r ++ replicate (length fs) (Global I64 True (I64Const 0))}
    , resourceExports = resourceExports p ++ map counter counters
    , procedures = map tick counters }

-- | Inline hot straight-line callees after specialization. Omit InlineSmall
-- from passes when cold callees should remain calls. Zero counts stay cold.
compileHot :: [Pass] -> Word64 -> M.Map Text Word64 -> Program -> Either LinkError Artifact
compileHot passes threshold counts p = do
  base <- compileWith passes p
  let indices = functionIndices base
      hot = S.fromList [i | (name,n) <- M.toList counts, n > 0, n >= threshold,
                            Just i <- [M.lookup name indices]]
      names = map fst (hostFunctions p) ++ map symbol (procedures p)
  v <- either (Left . ValidationFailed) Right $ do
    edited <- validate (inlineHot hot (toModule (validated base)))
    optimizeWith [FuseLocals,FoldIntegers] edited
  pure base { validated = v, wasm = encodeNamed names v, wat = renderWat v }
