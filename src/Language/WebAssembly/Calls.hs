-- | Call optimizations on validated functions. Neither pass changes indices.
module Language.WebAssembly.Calls (tailLoops, inlineSmall, inlineHot) where

import Control.Monad.Trans.State.Strict (State, get, put, runState)
import qualified Data.Set as S
import qualified Data.Sequence as Seq
import Data.Word (Word32)
import Language.WebAssembly.AST
import Language.WebAssembly.Numeric (numeric)

-- | Turn self tail calls into jumps back to a loop. Additional locals
-- require fresh defaults on each entry, so leave those functions alone.
tailLoops :: Module -> Module
tailLoops (ModuleWith r imports fs exports) =
  ModuleWith r imports (zipWith lower [fromIntegral (length imports)..] fs) exports
  where
    lower i (Function sig@(FunctionType ps rs) [] body)
      | any recursive body =
          Function sig [] [LoopSig (FunctionType [] rs) (walk 0 body)]
      where
        recursive (ReturnCall j) = j == FuncIdx i
        recursive (BlockSig _ xs) = any recursive xs
        recursive (LoopSig _ xs) = any recursive xs
        recursive (IfSig _ xs ys) = any recursive xs || any recursive ys
        recursive _ = False
        -- All arguments have already been evaluated. Pop in reverse order
        -- so swaps and repeated uses of old parameter values are safe.
        assign = reverse (zipWith (\n _ -> LocalSet (LocalIdx n)) [0..] ps)
        walk depth = concatMap (lowerOp depth)
        lowerOp depth op = case op of
          ReturnCall j | j == FuncIdx i -> assign ++ [Br (LabelIdx depth)]
          BlockSig t xs -> [BlockSig t (inner xs)]
          LoopSig t xs -> [LoopSig t (inner xs)]
          IfSig t xs ys -> [IfSig t (inner xs) (inner ys)]
          Br l -> [Br (shiftLabel l)]
          BrIf l -> [BrIf (shiftLabel l)]
          BrTable ls l -> [BrTable (map shiftLabel ls) (shiftLabel l)]
          _ -> [op]
          where
            inner = walk (depth+1)
            -- Only the implicit function label crosses the new loop.
            shiftLabel l@(LabelIdx n) | n == depth = LabelIdx (n+1)
                                      | otherwise = l
    lower _ f = f

-- | Inline small straight-line i32 functions, including calls to host
-- imports. The input snapshot prevents recursive expansion. All eligible
-- callees share one scratch area because their live ranges never overlap.
inlineSmall :: Module -> Module
inlineSmall = inlineWhere (const True) 12 64

-- | Spend a larger per-caller budget only on observed hot targets.
inlineHot :: S.Set FuncIdx -> Module -> Module
inlineHot hot = inlineWhere (`S.member` hot) 36 96

inlineWhere :: (FuncIdx -> Bool) -> Int -> Int -> Module -> Module
inlineWhere eligible limit allowance (ModuleWith r imports fs exports) =
  ModuleWith r imports (map change fs) exports
  where
    imported = length imports
    candidates = Seq.fromList (map candidate fs)
    candidate (Function (FunctionType ps rs) ls ops)
      | length ps + length ls <= 8 && all (== I32) (ps ++ rs ++ ls)
        && length ops <= limit && all straight ops = Just (length ps,length ls,ops)
      | otherwise = Nothing
    straight op = case op of
      Call (FuncIdx i) -> fromIntegral i < imported
      LocalGet _ -> True
      LocalSet _ -> True
      LocalTee _ -> True
      I32Const _ -> True
      Drop -> True
      Select -> True
      _ -> case numeric op of
        Just _ -> True
        Nothing -> False
    change (Function sig@(FunctionType ps _) ls body) =
      let base = fromIntegral (length ps + length ls)
          (ops,(_,slots)) = runState (visit base body) (allowance,0)
      in Function sig (ls ++ replicate slots I32) ops
    visit :: Word32 -> [Instruction] -> State (Int,Int) [Instruction]
    visit base = fmap concat . mapM (expand base)
    expand base op = case op of
      BlockSig t xs -> pure . BlockSig t <$> visit base xs
      LoopSig t xs -> pure . LoopSig t <$> visit base xs
      IfSig t xs ys -> do
        yes <- visit base xs
        no <- visit base ys
        pure [IfSig t yes no]
      Call (FuncIdx i) | eligible (FuncIdx i), Just (Just (arity,locals,ops)) <- Seq.lookup (fromIntegral i - imported) candidates -> do
        (budget,slots) <- get
        let slot n = LocalIdx (base + fromIntegral n)
            store = [LocalSet (slot n) | n <- reverse [0..arity-1]]
            clear = concat [[I32Const 0,LocalSet (slot n)] | n <- [arity..arity+locals-1]]
            -- A unary expression can consume its argument in place.
            direct = case (arity,locals,ops) of
              (1,0,LocalGet (LocalIdx 0):rest) | not (any localOp rest) -> Just rest
              _ -> Nothing
            code = maybe (store ++ clear ++ map (rename base) ops) id direct
            needed = maybe (arity+locals) (const 0) direct
            cost = max 1 (length code - 1)
        if budget < cost then pure [op] else do
          put (budget-cost,max slots needed)
          pure code
      _ -> pure [op]
    localOp (LocalGet _) = True
    localOp (LocalSet _) = True
    localOp (LocalTee _) = True
    localOp _ = False
    rename base op = case op of
      LocalGet i -> LocalGet (offset i)
      LocalSet i -> LocalSet (offset i)
      LocalTee i -> LocalTee (offset i)
      _ -> op
      where offset (LocalIdx i) = LocalIdx (base+i)
