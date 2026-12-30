{-# LANGUAGE BangPatterns #-}
module Language.WebAssembly.Optimize
  ( Pass (..), optimize, optimizeWith, transform, rewrite ) where

import Data.List (foldl')
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Language.WebAssembly.AST
import Language.WebAssembly.Validate
import Language.WebAssembly.Scan (vectorizeScans, fastForward)
import Language.WebAssembly.Calls (inlineSmall, tailLoops)
import Language.WebAssembly.Specialize (specialize, scalarReplace)

data Pass = FoldIntegers | RemoveNops | RemoveDeadCode | FuseLocals | SpecializeGC | TailLoops | InlineSmall | VectorizeScans | FastForward
          | ReuseExpressions -- ^ Reuse available integer expressions in locals.
          | HoistInvariants -- ^ Move invariant assignments from loop prefixes.
          | ScalarReplace -- ^ Lower nonescaping record fields to numeric locals.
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
    step m ScalarReplace = scalarReplace m
    step m HoistInvariants = mapBodies (concatMap hoist) m
    step (ModuleWith r is fs es) ReuseExpressions =
      ModuleWith r is [Function t ls (fst (reuse M.empty xs)) | Function t ls xs <- fs] es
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

-- A closed expression consumes no surrounding operands. Only total
-- integer instructions are eligible, never loads, globals, calls or div.
type Expression = (Instruction, Instruction, Instruction)
type Available = M.Map Expression LocalIdx

expression :: Instruction -> Instruction -> Instruction -> Maybe Expression
expression a b op
  | atom a && atom b && op `elem` commutative = Just (min a b,max a b,op)
  | atom a && atom b && op `elem` ordered = Just (a,b,op)
  | otherwise = Nothing
  where
    atom (LocalGet _) = True
    atom (I32Const _) = True
    atom (I64Const _) = True
    atom _ = False
    commutative = [I32Add,I32Mul,I32And,I32Or,I32Xor,I32Eq,I32Ne,
                   I64Add,I64Mul,I64And,I64Or,I64Xor,I64Eq,I64Ne]
    ordered = [I32Sub,I32Shl,I32ShrU,I32ShrS,I32Rotl,I32Rotr,
               I64Sub,I64Shl,I64ShrU,I64ShrS,I64Rotl,I64Rotr]

destination :: Instruction -> Maybe LocalIdx
destination (LocalSet i) = Just i
destination (LocalTee i) = Just i
destination _ = Nothing

writes :: [Instruction] -> [LocalIdx]
writes = concatMap collect
  where
    collect (BlockSig _ xs) = writes xs
    collect (LoopSig _ xs) = writes xs
    collect (IfSig _ xs ys) = writes xs ++ writes ys
    collect op = maybe [] pure (destination op)

depends :: (LocalIdx -> Bool) -> Expression -> Bool
depends changed (a,b,_) = any affected [a,b]
  where
    affected (LocalGet i) = changed i
    affected _ = False

forget :: (LocalIdx -> Bool) -> Available -> Available
forget changed = M.filterWithKey (\key i -> not (changed i || depends changed key))

-- Retain a value across a join only if both paths provide the same
-- local. A branch may bypass a later assignment, so discard all facts
-- on a possible early exit. Loop back edges invalidate every loop write.
reuse :: Available -> [Instruction] -> ([Instruction],Available)
reuse initial = walk initial []
  where
    walk facts acc [] = (reverse acc,facts)
    walk facts acc (a:b:op:rest)
      | Just key <- expression a b op =
          let code = case M.lookup key facts of
                Just i -> LocalGet i : acc
                Nothing -> op:b:a:acc
          in case rest of
            store:more | Just i <- destination store ->
              let valid = forget (==i) facts
                  next | depends (==i) key || M.size valid >= 64 = valid
                       | otherwise = M.insert key i valid
              in walk next (store:code) more
            _ -> walk facts code rest
    walk !facts acc (op:rest) = case op of
      BlockSig t xs -> nested (BlockSig t) xs facts
      LoopSig t xs -> nested (LoopSig t) xs (stable xs)
      IfSig t xs ys ->
        let (yes,left) = reuse facts xs
            (no,right) = reuse facts ys
            common = M.filterWithKey (\k i -> M.lookup k right == Just i) left
            after = if any branches xs || any branches ys then stable (xs ++ ys) else common
        in walk after (IfSig t yes no:acc) rest
      _ -> walk (maybe facts (\i -> forget (==i) facts) (destination op)) (op:acc) rest
      where
        stable xs = let changed = S.fromList (writes xs) in forget (`S.member` changed) facts
        nested build xs incoming =
          walk (stable xs) (build (fst (reuse incoming xs)):acc) rest
    branches (Br _) = True
    branches (BrIf _) = True
    branches (BrTable _ _) = True
    branches (BlockSig _ xs) = any branches xs
    branches (LoopSig _ xs) = any branches xs
    branches (IfSig _ xs ys) = any branches xs || any branches ys
    branches _ = False

-- Loop entry always executes the prefix. Move only single assignments
-- whose operands are constant throughout the loop. A tee still pushes
-- its value on every iteration. No new locals or label shifts are needed.
hoist :: Instruction -> [Instruction]
hoist (LoopSig sig body) = move counts body
  where
    counts = M.fromListWith (+) [(i,1::Int) | i <- writes body]
    move changed (a:b:op:store:rest)
      | Just key <- expression a b op
      , Just i <- destination store
      , M.lookup i changed == Just 1
      , not (depends (`M.member` changed) key) =
          a:b:op:LocalSet i:case store of
            LocalTee _ -> [LoopSig sig (LocalGet i:rest)]
            _ -> move (M.delete i changed) rest
    move _ xs = [LoopSig sig xs]
hoist op = [op]
