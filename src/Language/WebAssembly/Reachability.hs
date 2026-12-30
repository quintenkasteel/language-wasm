-- | Reachability in the convenience AST. Imports stay in declaration
-- order because resolving an import is observable at instantiation.
module Language.WebAssembly.Reachability (compact) where

import qualified Data.Map.Strict as M
import Data.Maybe (maybeToList)
import qualified Data.Set as S
import Language.WebAssembly.AST
import Language.WebAssembly.Optimize (rewrite)
import Language.WebAssembly.Validate (ValidatedModule, toModule)

compact :: ValidatedModule -> (Module, M.Map FuncIdx FuncIdx)
compact checked = (ModuleWith resources imports kept (map reexport exports), indices)
  where
    ModuleWith r imports fs exports = toModule checked
    ids = map FuncIdx [0..]
    (external,internal) = splitAt (length imports) ids
    defs = zip internal fs
    graph = M.fromList [(i,concatMap edges body) | (i,Function _ _ body) <- defs]
    roots = external ++ [i | Export _ i <- exports] ++ maybeToList (start r)
         ++ concatMap snd (elements r)
    live = visit S.empty roots
    visit seen [] = seen
    visit seen (i:rest)
      | S.member i seen = visit seen rest
      | otherwise = visit (S.insert i seen) (M.findWithDefault [] i graph ++ rest)
    edges op = case op of
      Call i -> [i]
      ReturnCall i -> [i]
      RefFunc i -> [i]
      BlockSig _ xs -> concatMap edges xs
      LoopSig _ xs -> concatMap edges xs
      IfSig _ xs ys -> concatMap edges xs ++ concatMap edges ys
      _ -> []
    indices = M.fromAscList (zip (S.toAscList live) ids)
    -- Only roots and outgoing edges of live definitions are remapped.
    remap i = indices M.! i
    rename op = case op of
      Call i -> Call (remap i)
      ReturnCall i -> ReturnCall (remap i)
      RefFunc i -> RefFunc (remap i)
      _ -> op
    reexport (Export name i) = Export name (remap i)
    reexport other = other
    kept = [Function sig locals (rewrite (map rename) ops)
           | (i,Function sig locals ops) <- defs, S.member i live]
    resources = r
      { start = remap <$> start r
      , elements = [(p,map remap group) | (p,group) <- elements r]
      , declaredFunctions = [remap i | i <- declaredFunctions r, S.member i live] }
