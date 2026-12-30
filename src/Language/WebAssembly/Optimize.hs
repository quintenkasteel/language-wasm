module Language.WebAssembly.Optimize
  ( Pass (..), optimize, optimizeWith, transform, rewrite ) where

import Data.List (foldl')
import Language.WebAssembly.AST
import Language.WebAssembly.Validate
import Language.WebAssembly.Scan (vectorizeScans, fastForward)
import Language.WebAssembly.Calls (inlineSmall, tailLoops)
import Language.WebAssembly.Specialize (specialize)

data Pass = FoldIntegers | RemoveNops | RemoveDeadCode | FuseLocals | SpecializeGC | TailLoops | InlineSmall | VectorizeScans | FastForward
  deriving (Eq,Show,Enum,Bounded)

-- | Bottom-up, including both arms of conditionals. Revalidate after edits.
transform :: ([Instruction] -> [Instruction]) -> ValidatedModule -> Either ValidationError ValidatedModule
transform f v = validate (ModuleWith res imports (map change fs) exports)
  where
    ModuleWith res imports fs exports = toModule v
    change (Function s ls body) = Function s ls (rewrite f body)

rewrite :: ([Instruction] -> [Instruction]) -> [Instruction] -> [Instruction]
rewrite f = go
  where
    go = f . map nested
    nested (BlockSig t xs) = BlockSig t (go xs)
    nested (LoopSig t xs) = LoopSig t (go xs)
    nested (IfSig t xs ys) = IfSig t (go xs) (go ys)
    nested op = op

optimize :: ValidatedModule -> Either ValidationError ValidatedModule
optimize = optimizeWith [RemoveDeadCode,RemoveNops,FuseLocals,SpecializeGC,FoldIntegers]

optimizeWith :: [Pass] -> ValidatedModule -> Either ValidationError ValidatedModule
optimizeWith passes v = validate (foldl' step (toModule v) passes)
  where
    step m FastForward = fastForward m
    step m VectorizeScans = vectorizeScans m
    step m TailLoops = tailLoops m
    step m InlineSmall = inlineSmall m
    step m SpecializeGC = specialize m
    step m RemoveNops = mapBodies (filter (/= Nop)) m
    step m RemoveDeadCode = mapBodies removeDeadCode m
    step m FuseLocals = mapBodies fuseLocals m
    step m FoldIntegers = mapBodies foldIntegers m
    mapBodies f (ModuleWith r is fs es) =
      ModuleWith r is [Function t ls (rewrite f xs) | Function t ls xs <- fs] es

removeDeadCode :: [Instruction] -> [Instruction]
removeDeadCode = live
  where
    live [] = []
    live (x:xs) = x : case x of
      Return -> []
      ReturnCall _ -> []
      ReturnCallRef _ -> []
      Unreachable -> []
      Br _ -> []
      BrTable _ _ -> []
      _ -> live xs
fuseLocals :: [Instruction] -> [Instruction]
fuseLocals = fuse
  where
    fuse (LocalSet i:LocalGet j:xs) | i == j = LocalTee i : fuse xs
    fuse (x:xs) = x : fuse xs
    fuse [] = []
foldIntegers :: [Instruction] -> [Instruction]
foldIntegers = reverse . foldl' step []
  where
    -- Fixed-width Haskell arithmetic wraps like Wasm. Never erase a trap.
    step (I32Const b:I32Const a:xs) I32Add = I32Const (a+b):xs
    step (I32Const b:I32Const a:xs) I32Sub = I32Const (a-b):xs
    step (I32Const b:I32Const a:xs) I32Mul = I32Const (a*b):xs
    step (I64Const b:I64Const a:xs) I64Add = I64Const (a+b):xs
    step (I64Const b:I64Const a:xs) I64Sub = I64Const (a-b):xs
    step (I64Const b:I64Const a:xs) I64Mul = I64Const (a*b):xs
    step (I32Const n:xs) I32Eqz = I32Const (if n == 0 then 1 else 0):xs
    step (I64Const n:xs) I64Eqz = I32Const (if n == 0 then 1 else 0):xs
    step xs op = op:xs
