-- | Bounded partial evaluation of immutable, locally constructed WasmGC
-- values. Only total integer expressions may be duplicated. A failed
-- proof leaves the entire function unchanged.
module Language.WebAssembly.Specialize (specialize, scalarReplace) where

import Control.Monad (guard)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, get, put)
import qualified Data.Int
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.Sequence as Seq
import qualified Data.Set as S
import Language.WebAssembly.AST

data Value = Scalar [Instruction] | Object [Value] | Null | Target FuncIdx

-- Fuel is shared by the entire call tree, including recursive folds.
-- Emitted effects are stored in reverse execution order.
type Eval = StateT (Int, [([Instruction], FuncIdx)]) Maybe

emitCalls :: [([Instruction], FuncIdx)] -> [Instruction]
emitCalls = concatMap (\(args, i) -> args ++ [Call i]) . reverse

spend :: Eval ()
spend = do
  (fuel, effects) <- get
  guard (fuel > 0)
  put (fuel - 1, effects)

scalar :: Value -> Eval [Instruction]
scalar (Scalar ops) = pure ops
scalar _ = fail "escaping reference"

-- Combine offsets modulo 2^32. Scalars contain only total, pure operations.
combine :: Instruction -> [Instruction] -> [Instruction] -> [Instruction]
combine I32Add [I32Const a] [I32Const b] = [I32Const (a + b)]
combine I32Add [I32Const a] b = addOffset b a
combine I32Add a [I32Const b] = addOffset a b
combine op a b = a ++ b ++ [op]

addOffset :: [Instruction] -> Data.Int.Int32 -> [Instruction]
addOffset ops 0 = ops
addOffset ops n = case reverse ops of
  I32Add : I32Const k : rest -> addOffset (reverse rest) (k + n)
  _ -> ops ++ [I32Const n, I32Add]

specialize :: Module -> Module
specialize (ModuleWith res imports fs exports) =
  ModuleWith res imports (map change fs) exports
  where
    types = Seq.fromList (recTypes res)
    targets = Seq.fromList (map Left imports ++ map Right fs)
    change original@(Function sig@(FunctionType ps rs) _ body)
      | all (== I32) (ps ++ rs),
        any allocation body =
          fromMaybe original $ flip evalStateT (256, []) $ do
            let args = [Scalar [LocalGet (LocalIdx i)] | i <- take (length ps) [0 ..]]
            values <- execute original args
            result <- concat <$> mapM scalar values
            (_, effects) <- get
            -- Reuse a computed value across a final void callback.
            let temp = LocalIdx (fromIntegral (length ps))
                (locals, code) = case effects of
                  ((argsForCall, callee) : earlier)
                    | rs == [I32],
                      length result > 2,
                      argsForCall == result ->
                        ([I32], emitCalls earlier ++ result ++ [LocalTee temp, Call callee, LocalGet temp])
                  _ -> ([], emitCalls effects ++ result)
            guard (length code <= length body)
            pure (Function sig locals code)
      | otherwise = original
    allocation (Call (FuncIdx i)) =
      case Seq.lookup (fromIntegral i) targets of
        Just (Right (Function _ _ ops)) -> any constructs ops
        _ -> False
    allocation op = constructs op
    constructs (StructNew _) = True
    constructs (IfSig _ yes no) = any constructs yes || any constructs no
    constructs _ = False

    execute :: Function -> [Value] -> Eval [Value]
    execute (Function (FunctionType _ rs) _ ops) args = do
      let locals = M.fromList (zip (map LocalIdx [0 ..]) args)
      stack <- run locals [] ops
      guard (length stack == length rs)
      pure (reverse stack)

    invoke :: FuncIdx -> [Value] -> Eval [Value]
    invoke i@(FuncIdx n) stack = do
      Just target <- pure (Seq.lookup (fromIntegral n) targets)
      let FunctionType ps rs = either (\(Import _ _ t) -> t) (\(Function t _ _) -> t) target
          (inputs, rest) = splitAt (length ps) stack
      guard (length inputs == length ps)
      case target of
        Right f -> do
          values <- execute f (reverse inputs)
          pure (reverse values ++ rest)
        Left _ -> do
          -- Calls into JS are observable. Preserve order and arguments.
          guard (null rs)
          code <- concat <$> mapM scalar (reverse inputs)
          (fuel, effects) <- get
          put (fuel, (code, i) : effects)
          pure rest

    run :: M.Map LocalIdx Value -> [Value] -> [Instruction] -> Eval [Value]
    run _ stack [] = pure stack
    run locals stack (op : ops) = do
      spend
      let next xs = run locals xs ops
      case (op, stack) of
        (I32Const _, _) -> next (Scalar [op] : stack)
        (LocalGet i, _) -> do
          Just x <- pure (M.lookup i locals)
          next (x : stack)
        (LocalSet i, x : xs) -> run (M.insert i x locals) xs ops
        (LocalTee i, x : _) -> run (M.insert i x locals) stack ops
        (Drop, _ : xs) -> next xs
        (RefNull _, _) -> next (Null : stack)
        (RefFunc i, _) -> next (Target i : stack)
        (StructNew (TypeIdx i), _) -> do
          Just (Struct fields) <- pure (Seq.lookup (fromIntegral i) types)
          guard (all (\(Field _ mut) -> not mut) fields)
          let (values, xs) = splitAt (length fields) stack
          guard (length values == length fields)
          next (Object (reverse values) : xs)
        (StructGet _ i, Object fields : xs) -> do
          x : _ <- pure (drop (fromIntegral i) fields)
          next (x : xs)
        (RefIsNull, x : xs) -> case x of
          Null -> next (Scalar [I32Const 1] : xs)
          Object _ -> next (Scalar [I32Const 0] : xs)
          Target _ -> next (Scalar [I32Const 0] : xs)
          _ -> fail "unknown nullability"
        (IfSig _ yes no, Scalar [I32Const c] : xs) ->
          run locals xs ((if c == 0 then no else yes) ++ ops)
        (CallRef _, Target i : xs) -> invoke i xs >>= next
        (Call i, _) -> invoke i stack >>= next
        (ReturnCall i, _) | null ops -> invoke i stack
        (ReturnCallRef _, Target i : xs) | null ops -> invoke i xs
        (_, Scalar b : Scalar a : xs) | op `elem` [I32Add, I32Sub, I32Mul, I32And, I32Or, I32Xor] -> do
          guard (length a + length b < 64)
          next (Scalar (combine op a b) : xs)
        _ -> fail "unsupported operation or possible trap"

-- | Replace a fresh record stored at function scope when its only
-- subsequent uses are reads of individual fields. Values stay in the
-- original evaluation order, including effectful field initializers.
-- Follow straight-line copies. Reject writes and any other use of the reference.
scalarReplace :: Module -> Module
scalarReplace (ModuleWith r imports fs exports) =
  ModuleWith r imports (map change fs) exports
  where
    types = Seq.fromList (recTypes r)
    change (Function sig@(FunctionType ps _) locals body) =
      let base = length ps + length locals
          (extra,ops) = scan base (16::Int) body
      in Function sig (locals ++ extra) ops
    scan _ _ [] = ([],[])
    scan _ 0 xs = ([],xs)
    scan base fuel (StructNew ty@(TypeIdx k):store:rest)
      | Just (Struct fields) <- Seq.lookup (fromIntegral k) types
      , length fields <= 8
      , let values = [t | Field t _ <- fields]
      , all (`elem` [I32,I64,F32,F64,V128]) values
      , Just (ref,uses) <- binding store rest =
          let slots = take (length fields) (map LocalIdx [fromIntegral base..])
          in case projections ref ty (Seq.fromList slots) uses of
            Just reduced ->
              let (extra,ops) = scan (base + length fields) (fuel-1) reduced
              in (values ++ extra,map LocalSet (reverse slots) ++ ops)
            Nothing ->
              let (extra,ops) = scan base (fuel-1) rest
              in (extra,StructNew ty:store:ops)
    scan base fuel (op:rest) =
      let (extra,ops) = scan base fuel rest
      in (extra,op:ops)
    binding (LocalSet ref) rest = Just (ref,rest)
    binding (LocalTee ref) rest = Just (ref,LocalGet ref:rest)
    binding _ _ = Nothing

projections :: LocalIdx -> TypeIdx -> Seq.Seq LocalIdx -> [Instruction] -> Maybe [Instruction]
projections ref ty slots = walk True (S.singleton ref)
  where
    -- A copy must dominate every later use. Nested scopes can observe
    -- aliases but cannot introduce them across joins or loop back edges.
    walk _ _ [] = Just []
    walk True refs (LocalGet i:LocalSet j:rest)
      | S.member i refs = walk True (S.insert j refs) rest
    walk top refs (LocalGet i:StructGet t field:rest)
      | S.member i refs && t == ty = do
          slot <- Seq.lookup (fromIntegral field) slots
          (LocalGet slot :) <$> walk top refs rest
    walk top refs (op:rest) = (:) <$> check refs op <*> walk top refs rest
    check refs (LocalGet i) | S.member i refs = Nothing
    check refs (LocalSet i) | S.member i refs = Nothing
    check refs (LocalTee i) | S.member i refs = Nothing
    check refs (BlockSig t xs) = BlockSig t <$> walk False refs xs
    check refs (LoopSig t xs) = LoopSig t <$> walk False refs xs
    check refs (IfSig t xs ys) = IfSig t <$> walk False refs xs <*> walk False refs ys
    check _ op = Just op
