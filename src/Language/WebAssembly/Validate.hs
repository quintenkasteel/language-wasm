module Language.WebAssembly.Validate
  ( ValidatedModule, validate, toModule, ValidationError (..), Problem (..) ) where

import Control.Monad (foldM, forM_, unless, when)
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Maybe (isNothing)
import Data.Text (Text)
import Language.WebAssembly.AST
import Language.WebAssembly.Numeric (numeric, accessInfo)

newtype ValidatedModule = Checked Module deriving (Eq, Show)

toModule :: ValidatedModule -> Module
toModule (Checked m) = m

-- | Zero-based function and instruction positions. Stack top comes first.
data ValidationError
  = InvalidResource String
  | DuplicateExport Text
  | UnknownExport Text FuncIdx
  | At FuncIdx Int Problem
  | WrongResult FuncIdx [ValueType] [ValueType]
  deriving (Eq, Show)

data Problem = UnknownLocal LocalIdx | UnknownFunction FuncIdx
             | Underflow | Mismatch ValueType ValueType | UnknownLabel LabelIdx
             | BadBranchTable | WrongBlockResult | InvalidTailCall | Unsupported Instruction
             | MissingMemory | MissingTable | BadAlignment | InvalidGlobal GlobalIdx
             | Inside Int Problem deriving (Eq, Show)

validate :: Module -> Either ValidationError ValidatedModule
validate m@(ModuleWith res imports functions exports) = do
  let invalid msg = Left (InvalidResource msg)
      limits cap (Limits lo hi) = when (lo > cap || maybe False (\n -> n < lo || n > cap) hi)
        (invalid "invalid limits")
      known (FuncIdx i) = Seq.lookup (fromIntegral i) signatures
  mapM_ (limits 65536) (memory res)
  mapM_ (limits maxBound) (table res)
  when (isNothing (memory res) && not (null (segments res))) (invalid "data needs memory")
  when (isNothing (table res) && not (null (elements res))) (invalid "elements need table")
  forM_ (elements res) $ \(_,fs) -> when (any (isNothing . known) fs) (invalid "unknown element")
  forM_ (start res) $ \i -> unless (known i == Just (Signature [] Nothing)) (invalid "invalid start")
  forM_ (globals res) $ \(Global t _ op) -> case (t,op) of
    (I32,I32Const _) -> pure ()
    (I64,I64Const _) -> pure ()
    (F32,F32Const _) -> pure ()
    (F64,F64Const _) -> pure ()
    _ -> invalid "invalid global initializer"
  _ <- foldM checkExport Set.empty exports
  forM_ (zip [length imports ..] functions) checkFunction
  pure (Checked m)
  where
    signatures = Seq.fromList ([s | Import _ _ s <- imports] ++ [s | Function s _ _ <- functions])
    checkExport names ex = do
      let verify n ok err = if ok then pure n else Left err
      name <- case ex of
        Export n idx@(FuncIdx i) -> verify n (fromIntegral i < Seq.length signatures) (UnknownExport n idx)
        ExportMemory n -> verify n (memory res /= Nothing) (InvalidResource "missing memory")
        ExportTable n -> verify n (table res /= Nothing) (InvalidResource "missing table")
        ExportGlobal n (GlobalIdx i) -> verify n (fromIntegral i < length (globals res)) (InvalidResource "missing global")
      when (Set.member name names) (Left (DuplicateExport name))
      pure (Set.insert name names)
    checkFunction (index, Function (Signature params result) locals body) = do
      let fid = FuncIdx (fromIntegral index)
          types = Seq.fromList (params ++ locals)
          expected = maybe [] pure result
          check = frame res types signatures result [result]
      case check body of
        Left (pc, problem) -> Left (At fid pc problem)
        Right (Stack dead actual) ->
          unless (matches dead expected actual) (Left (WrongResult fid expected [t | Just t <- actual]))

-- Each structured arm has a fresh operand stack. In unreachable code the
-- bottom is polymorphic, but values explicitly pushed still have types.
data Stack = Stack Bool [Maybe ValueType]

matches :: Bool -> [ValueType] -> [Maybe ValueType] -> Bool
matches dead expected actual =
  (if dead then (<=) else (==)) (length actual) (length expected)
  && and (zipWith (\x y -> maybe True (== x) y) expected actual)

push :: Maybe ValueType -> Stack -> Stack
push t (Stack d xs) = Stack d (t:xs)

popAny :: Stack -> Either Problem (Maybe ValueType, Stack)
popAny (Stack d (t:ts)) = Right (t,Stack d ts)
popAny s@(Stack True []) = Right (Nothing,s)
popAny _ = Left Underflow

pop :: Stack -> ValueType -> Either Problem Stack
pop s t = do
  (x,rest) <- popAny s
  case x of
    Just y | t /= y -> Left (Mismatch t y)
    _ -> Right rest

frame :: Resources -> Seq.Seq ValueType -> Seq.Seq Signature -> Maybe ValueType -> [Maybe ValueType]
      -> [Instruction] -> Either (Int,Problem) Stack
frame res locals functions result labels body = foldM step (Stack False []) (zip [0..] body)
  where
    step s (pc,op) = either (Left . (,) pc) Right (effect s op)
    dead = Stack True []
    give t = maybe id (push . Just) t
    takeResult s = maybe (Right s) (pop s)
    local i@(LocalIdx n) = maybe (Left (UnknownLocal i)) Right (Seq.lookup (fromIntegral n) locals)
    label i@(LabelIdx n) = case drop (fromIntegral n) labels of
      t:_ -> Right t
      [] -> Left (UnknownLabel i)
    arm target t ops = case frame res locals functions result (target:labels) ops of
      Left (pc,e) -> Left (Inside pc e)
      Right (Stack d xs) -> unless (matches d (maybe [] pure t) xs) (Left WrongBlockResult)
    call s i@(FuncIdx n) tailCall = do
      Signature args r <- maybe (Left (UnknownFunction i)) Right (Seq.lookup (fromIntegral n) functions)
      rest <- foldM pop s (reverse args)
      when (tailCall && r /= result) (Left InvalidTailCall)
      pure (if tailCall then dead else give r rest)
    global i@(GlobalIdx n) = case drop (fromIntegral n) (globals res) of
      g:_ -> Right g
      [] -> Left (InvalidGlobal i)
    mem s args r = do
      when (isNothing (memory res)) (Left MissingMemory)
      give r <$> foldM pop s args
    effect s op = case op of
      GlobalGet i -> do
        Global t _ _ <- global i
        pure (push (Just t) s)
      GlobalSet i -> do
        Global t mutable _ <- global i
        unless mutable (Left (InvalidGlobal i))
        pop s t
      Access a (MemArg align _) -> do
        let (_,t,limit) = accessInfo a
        when (align > limit) (Left BadAlignment)
        if a >= Store32 then mem s [t,I32] Nothing else mem s [I32] (Just t)
      MemorySize -> mem s [] (Just I32)
      MemoryGrow -> mem s [I32] (Just I32)
      MemoryFill -> mem s [I32,I32,I32] Nothing
      MemoryCopy -> mem s [I32,I32,I32] Nothing
      CallIndirect (Signature args r) -> do
        when (isNothing (table res)) (Left MissingTable)
        give r <$> foldM pop s (I32 : reverse args)
      I32Const _ -> pure (give (Just I32) s)
      I64Const _ -> pure (give (Just I64) s)
      F32Const _ -> pure (give (Just F32) s)
      F64Const _ -> pure (give (Just F64) s)
      LocalGet i -> (\t -> push (Just t) s) <$> local i
      LocalSet i -> local i >>= pop s
      LocalTee i -> do
        t <- local i
        push (Just t) <$> pop s t
      Drop -> snd <$> popAny s
      Select -> do
        (a,s1) <- pop s I32 >>= popAny
        (b,s2) <- popAny s1
        case (a,b) of
          (Just x,Just y) | x /= y -> Left (Mismatch x y)
          _ -> pure (push (maybe b Just a) s2)
      Call i -> call s i False
      ReturnCall i -> call s i True
      Return -> takeResult s result >> pure dead
      Nop -> pure s
      Unreachable -> pure dead
      Block t ops -> arm t t ops >> pure (give t s)
      Loop t ops -> arm Nothing t ops >> pure (give t s)
      If t yes no -> do
        rest <- pop s I32
        arm t t yes
        arm t t no
        pure (give t rest)
      Br i -> label i >>= takeResult s >> pure dead
      BrIf i -> do
        rest <- pop s I32
        t <- label i
        give t <$> takeResult rest t
      BrTable targets fallback -> do
        t <- label fallback
        forM_ targets $ \i -> do
          u <- label i
          unless (u == t) (Left BadBranchTable)
        pop s I32 >>= flip takeResult t >> pure dead
      _ -> case numeric op of
        Just (_,_,args,t) -> push (Just t) <$> foldM pop s (reverse args)
        Nothing -> Left (Unsupported op)
