{-# LANGUAGE BangPatterns #-}
module Language.WebAssembly.Optimize
  ( Pass (..), optimize, optimizeWith, transform, rewrite ) where

import Control.Monad.Trans.State.Strict (State, evalState, get, put)
import Data.Bits ((.&.), (.|.), xor, rotateL, rotateR, shiftL, shiftR)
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
          | ValueNumbering -- ^ Track equivalent integer computations through local copies and joins.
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
    step (ModuleWith r is fs es) ValueNumbering =
      ModuleWith r is [Function t ls (numberValues xs) | Function t ls xs <- fs] es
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
    step (I32Const b:I32Const a:xs) op
      | Just n <- bitwise 32 a b op = I32Const n:xs
    step (I64Const b:I64Const a:xs) op
      | Just n <- bitwise 64 a b op = I64Const n:xs
    -- Removing only the right operand leaves the left evaluation intact.
    -- An absorbing operand still consumes the evaluated value via drop.
    step (I32Const b:xs) op
      | b == 0 && op `elem` [I32Add,I32Sub,I32Or,I32Xor] = xs
      | b == 1 && op `elem` [I32Mul,I32DivS,I32DivU] = xs
      | b == -1 && op == I32And = xs
      | b .&. 31 == 0 && op `elem` [I32Shl,I32ShrU,I32ShrS,I32Rotl,I32Rotr] = xs
      | b == 0 && op `elem` [I32Mul,I32And] = I32Const 0:Drop:xs
      | b == -1 && op == I32Or = I32Const (-1):Drop:xs
    step (I64Const b:xs) op
      | b == 0 && op `elem` [I64Add,I64Sub,I64Or,I64Xor] = xs
      | b == 1 && op `elem` [I64Mul,I64DivS,I64DivU] = xs
      | b == -1 && op == I64And = xs
      | b .&. 63 == 0 && op `elem` [I64Shl,I64ShrU,I64ShrS,I64Rotl,I64Rotr] = xs
      | b == 0 && op `elem` [I64Mul,I64And] = I64Const 0:Drop:xs
      | b == -1 && op == I64Or = I64Const (-1):Drop:xs
    step (I32Const n:xs) I32Eqz = I32Const (if n == 0 then 1 else 0):xs
    step (I64Const n:xs) I64Eqz = I32Const (if n == 0 then 1 else 0):xs
    step xs op = op:xs
    bitwise width a b op
      | op `elem` [I32And,I64And] = Just (a .&. b)
      | op `elem` [I32Or,I64Or] = Just (a .|. b)
      | op `elem` [I32Xor,I64Xor] = Just (xor a b)
      | op `elem` [I32Shl,I64Shl] = Just (shiftL a count)
      | op `elem` [I32ShrS,I64ShrS] = Just (shiftR a count)
      | op `elem` [I32ShrU,I64ShrU] = Just (fromInteger ((toInteger a `mod` (2^width)) `shiftR` count))
      | op `elem` [I32Rotl,I64Rotl] = Just (rotateL a count)
      | op `elem` [I32Rotr,I64Rotr] = Just (rotateR a count)
      | otherwise = Nothing
      where count = fromIntegral b .&. (width-1)

-- A closed expression consumes no surrounding operands. Only total
-- integer instructions are eligible, never loads, globals, calls or div.
type Expression = (Instruction, Instruction, Instruction)
type Available = M.Map Expression LocalIdx

expression :: Instruction -> Instruction -> Instruction -> Maybe Expression
expression a b op
  | atom a && atom b && op `elem` commutative = Just (min a b,max a b,op)
  | atom a && atom b && op `elem` ordered = Just (a,b,op)
  | otherwise = Nothing

atom :: Instruction -> Bool
atom (LocalGet _) = True
atom (I32Const _) = True
atom (I64Const _) = True
atom _ = False

commutative, ordered :: [Instruction]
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
branches :: Instruction -> Bool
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

-- Numbers are shared across the function, availability is path-specific.
-- Intern binary nodes by number to keep repeated squaring linear in space.
data Number = Entry LocalIdx | Literal Instruction | Fresh Int deriving (Eq,Ord)
type Numbers = M.Map LocalIdx Number
type Numbering = State (Int,M.Map (Number,Number,Instruction) Number)

fresh :: Numbering Number
fresh = do
  (n,interned) <- get
  put (n+1,interned)
  pure (Fresh n)

numberValues :: [Instruction] -> [Instruction]
numberValues body = fst (evalState (visit M.empty [] body) (0,M.empty))
  where
    value env (LocalGet i) = M.findWithDefault (Entry i) i env
    value _ op = Literal op
    invalidate env xs = do
      let keys = S.toList (S.fromList (writes xs))
      ids <- mapM (const fresh) keys
      pure (M.union (M.fromList (zip keys ids)) env)
    intern a b op = do
      (n,interned) <- get
      let key | a > b && op `elem` commutative = (b,a,op)
              | otherwise = (a,b,op)
      case M.lookup key interned of
        Just v -> pure v
        Nothing -> do
          let v = Fresh n
          put (n+1,M.insert key v interned)
          pure v
    visit :: Numbers -> [Instruction] -> [Instruction] -> Numbering ([Instruction],Numbers)
    visit env acc [] = pure (reverse acc,env)
    visit env acc (a:b:op:rest)
      | Just _ <- expression a b op = do
          v <- intern (value env a) (value env b) op
          let code = case [i | (i,j) <- take 128 (M.toAscList env), j == v] of
                i:_ -> LocalGet i:acc
                [] -> op:b:a:acc
          case rest of
            store:more | Just i <- destination store -> visit (M.insert i v env) (store:code) more
            _ -> visit env code rest
    visit env acc (a:store:rest)
      | Just i <- destination store, atom a =
          visit (M.insert i (value env a) env) (store:a:acc) rest
    visit env acc (op:rest) = case op of
      IfSig t xs ys -> do
        (left,l) <- visit env [] xs
        (right,r) <- visit env [] ys
        fallback <- invalidate env (xs ++ ys)
        let agree = M.filterWithKey (\k v -> M.lookup k r == Just v) l
            joined | any branches xs || any branches ys = fallback
                   | otherwise = M.union agree fallback
        visit joined (IfSig t left right:acc) rest
      BlockSig t xs -> nested False (BlockSig t) xs
      LoopSig t xs -> nested True (LoopSig t) xs
      _ -> do
        next <- invalidate env [op]
        visit next (op:acc) rest
      where
        nested loop build xs = do
          initialNumbers <- if loop then invalidate env xs else pure env
          (ops,end) <- visit initialNumbers [] xs
          next <- if any branches xs then invalidate env xs else pure end
          visit next (build ops:acc) rest
