module Language.WebAssembly.Validate
  ( ValidatedModule, validate, toModule, ValidationError (..), Problem (..) ) where

import Control.Monad (foldM, forM_, unless, when)
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Foldable (toList)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Language.WebAssembly.AST
import qualified Language.WebAssembly.SIMD as V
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
             | InvalidGC String | InvalidSIMD
             | Inside Int Problem deriving (Eq, Show)

validate :: Module -> Either ValidationError ValidatedModule
validate m@(ModuleWith res imports functions exports) = do
  let invalid msg = Left (InvalidResource msg)
      limits cap (Limits lo hi) = when (lo > cap || maybe False (\n -> n < lo || n > cap) hi)
        (invalid "invalid limits")
      known (FuncIdx i) = Seq.lookup (fromIntegral i) signatures
  let values = concatMap compositeValues (recTypes res)
        ++ concatMap sigValues (toList signatures)
        ++ concat [ls | Function _ ls _ <- functions]
      typed = [s | FuncType s <- recTypes res]
  unless (all (validType res) values) (invalid "undefined type")
  when (any (anyNonDefault . localTypes) functions) (invalid "non-defaultable local")
  when (length typed /= Set.size (Set.fromList typed)) (invalid "ambiguous typed function")
  mapM_ (limits 65536) (memory res)
  mapM_ (limits maxBound) (table res)
  when (isNothing (memory res) && not (null (segments res))) (invalid "data needs memory")
  when (isNothing (table res) && not (null (elements res))) (invalid "elements need table")
  when (any (isNothing . known) (declaredFunctions res)) (invalid "undefined declared function")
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
    localTypes (Function _ ts _) = ts
    anyNonDefault = any (not . defaultable)
    declared = Set.fromList (declaredFunctions res ++ [i | Export _ i <- exports] ++ concatMap snd (elements res))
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
    checkFunction (index, Function (FunctionType params result) locals body) = do
      let fid = FuncIdx (fromIntegral index)
          types = Seq.fromList (params ++ locals)
          expected = reverse result
          check = frame res declared types signatures expected [expected] []
      case check body of
        Left (pc, problem) -> Left (At fid pc problem)
        Right (Stack dead actual) ->
          unless (matches dead expected actual) (Left (WrongResult fid expected [t | Just t <- actual]))

-- Each structured arm has a fresh operand stack. In unreachable code the
-- bottom is polymorphic, but values explicitly pushed still have types.
data Stack = Stack Bool [Maybe ValueType]

sigValues :: Signature -> [ValueType]
sigValues (FunctionType ps rs) = ps ++ rs

compositeValues :: Composite -> [ValueType]
compositeValues (FuncType s) = sigValues s
compositeValues (Struct fs) = [t | Field t _ <- fs]
compositeValues (Array (Field t _)) = [t]

validType :: Resources -> ValueType -> Bool
validType res (Ref _ (TypeIdx n)) = fromIntegral n < length (recTypes res)
validType _ _ = True

defaultable :: ValueType -> Bool
defaultable (Ref NonNull _) = False
defaultable _ = True

compatible :: ValueType -> ValueType -> Bool
compatible (Ref Nullable i) (Ref NonNull j) = i == j
compatible a b = a == b

matches :: Bool -> [ValueType] -> [Maybe ValueType] -> Bool
matches dead expected actual =
  (if dead then (<=) else (==)) (length actual) (length expected)
  && and (zipWith (\x y -> maybe True (compatible x) y) expected actual)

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
    Just y | not (compatible t y) -> Left (Mismatch t y)
    _ -> Right rest

frame :: Resources -> Set.Set FuncIdx -> Seq.Seq ValueType -> Seq.Seq Signature -> [ValueType] -> [[ValueType]] -> [ValueType]
      -> [Instruction] -> Either (Int,Problem) Stack
frame res declared locals functions result labels initial body = foldM step (Stack False (map Just (reverse initial))) (zip [0..] body)
  where
    step s (pc,op) = either (Left . (,) pc) Right (effect s op)
    dead = Stack True []
    give t = maybe id (push . Just) t
    takeResult = foldM pop
    giveMany ts s = foldr (push . Just) s ts
    local i@(LocalIdx n) = maybe (Left (UnknownLocal i)) Right (Seq.lookup (fromIntegral n) locals)
    label i@(LabelIdx n) = case drop (fromIntegral n) labels of
      t:_ -> Right t
      [] -> Left (UnknownLabel i)
    control s (FunctionType ps rs) isLoop bodies = do
      unless (all (validType res) (ps ++ rs)) (Left (InvalidGC "block type"))
      rest <- foldM pop s (reverse ps)
      let target = reverse (if isLoop then ps else rs)
      forM_ bodies $ \ops -> case frame res declared locals functions result (target:labels) ps ops of
        Left (pc,e) -> Left (Inside pc e)
        Right (Stack d xs) -> unless (matches d (reverse rs) xs) (Left WrongBlockResult)
      pure (giveMany (reverse rs) rest)
    call s i@(FuncIdx n) tailCall = do
      FunctionType args r <- maybe (Left (UnknownFunction i)) Right (Seq.lookup (fromIntegral n) functions)
      rest <- foldM pop s (reverse args)
      when (tailCall && reverse r /= result) (Left InvalidTailCall)
      pure (if tailCall then dead else giveMany (reverse r) rest)
    global i@(GlobalIdx n) = case drop (fromIntegral n) (globals res) of
      g:_ -> Right g
      [] -> Left (InvalidGlobal i)
    mem s args r = do
      when (isNothing (memory res)) (Left MissingMemory)
      give r <$> foldM pop s args
    invalid = Left . InvalidGC
    getType (TypeIdx i) = case drop (fromIntegral i) (recTypes res) of
      c:_ -> Right c
      _ -> invalid "unknown type"
    struct i = getType i >>= \c -> case c of
      Struct fs -> Right fs
      _ -> invalid "expected struct"
    member i j = do
      fs <- struct i
      case drop (fromIntegral j) fs of
        f:_ -> Right f
        _ -> invalid "unknown field"
    array i = getType i >>= \c -> case c of
      Array f -> Right f
      _ -> invalid "expected array"
    nonNull i = push (Just (Ref NonNull i))
    refCall s i tailCall = do
      c <- getType i
      case c of
        FuncType (FunctionType ps r) -> do
          rest <- foldM pop s (Ref Nullable i : reverse ps)
          when (tailCall && reverse r /= result) (Left InvalidTailCall)
          pure (if tailCall then dead else giveMany (reverse r) rest)
        _ -> invalid "expected function type"
    effect s op = case op of
      Simd name arg bytes -> do
        info <- maybe (Left InvalidSIMD) pure (M.lookup name V.byMnemonic)
        unless (length bytes == V.immediateCount info && all ((< V.laneBound info) . fromIntegral) bytes)
          (Left InvalidSIMD)
        case (V.alignment info,arg) of
          (Nothing,Nothing) -> pure ()
          (Just limit,Just (MemArg n _)) -> do
            when (isNothing (memory res)) (Left MissingMemory)
            when (n > limit) (Left BadAlignment)
          _ -> Left InvalidSIMD
        give (V.output info) <$> foldM pop s (reverse (V.inputs info))
      RefNull i -> getType i >> pure (push (Just (Ref Nullable i)) s)
      RefFunc i@(FuncIdx n) -> do
        unless (Set.member i declared) (invalid "undeclared function reference")
        sig <- maybe (Left (UnknownFunction i)) pure (Seq.lookup (fromIntegral n) functions)
        case [k | (k,FuncType t) <- zip [0..] (recTypes res), t == sig] of
          k:_ -> pure (nonNull (TypeIdx k) s)
          _ -> invalid "ref.func needs an explicit function type"
      RefIsNull -> do
        (t,rest) <- popAny s
        case t of
          Just x | x `elem` [I32,I64,F32,F64,V128] -> invalid "expected reference"
          _ -> pure (push (Just I32) rest)
      RefAsNonNull -> do
        (t,rest) <- popAny s
        case t of
          Just (Ref _ i) -> pure (nonNull i rest)
          Nothing -> pure (push Nothing rest)
          _ -> invalid "expected concrete reference"
      CallRef i -> refCall s i False
      ReturnCallRef i -> refCall s i True
      StructNew i -> do
        fs <- struct i
        nonNull i <$> foldM pop s [t | Field t _ <- reverse fs]
      StructNewDefault i -> do
        fs <- struct i
        unless (all defaultable [t | Field t _ <- fs]) (invalid "non-defaultable field")
        pure (nonNull i s)
      StructGet i j -> do
        Field t _ <- member i j
        push (Just t) <$> pop s (Ref Nullable i)
      StructSet i j -> do
        Field t mutable <- member i j
        unless mutable (invalid "immutable field")
        foldM pop s [t,Ref Nullable i]
      ArrayNew i -> do
        Field t _ <- array i
        nonNull i <$> foldM pop s [I32,t]
      ArrayNewDefault i -> do
        Field t _ <- array i
        unless (defaultable t) (invalid "non-defaultable array")
        nonNull i <$> pop s I32
      ArrayNewFixed i n -> do
        Field t _ <- array i
        -- Never expand an untrusted u32 count into a list. A polymorphic
        -- stack can supply all remaining elements once it is empty.
        let consume 0 st = Right st
            consume _ st@(Stack True []) = Right st
            consume k st = pop st t >>= consume (k-1)
        nonNull i <$> consume n s
      ArrayCopy dst src -> do
        Field target mutable <- array dst
        Field source _ <- array src
        unless mutable (invalid "immutable array")
        unless (compatible target source) (invalid "incompatible array elements")
        foldM pop s [I32,I32,Ref Nullable src,I32,Ref Nullable dst]
      ArrayGet i -> do
        Field t _ <- array i
        push (Just t) <$> foldM pop s [I32,Ref Nullable i]
      ArraySet i -> do
        Field t mutable <- array i
        unless mutable (invalid "immutable array")
        foldM pop s [t,I32,Ref Nullable i]
      ArrayLen -> do
        (t,rest) <- popAny s
        case t of
          Just (Ref _ i) -> array i >> pure (push (Just I32) rest)
          Nothing -> pure (push (Just I32) rest)
          _ -> invalid "expected array"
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
      CallIndirect sig@(FunctionType args r) -> do
        unless (all (validType res) (sigValues sig)) (invalid "indirect signature")
        when (isNothing (table res)) (Left MissingTable)
        giveMany (reverse r) <$> foldM pop s (I32 : reverse args)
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
        unless (all (\t -> t `elem` [I32,I64,F32,F64,V128]) (toList a ++ toList b)) (invalid "untyped select on references")
        case (a,b) of
          (Just x,Just y) | x /= y -> Left (Mismatch x y)
          _ -> pure (push (maybe b Just a) s2)
      Call i -> call s i False
      ReturnCall i -> call s i True
      Return -> takeResult s result >> pure dead
      Nop -> pure s
      Unreachable -> pure dead
      BlockSig t ops -> control s t False [ops]
      LoopSig t ops -> control s t True [ops]
      IfSig t yes no -> do
        rest <- pop s I32
        control rest t False [yes,no]
      Br i -> label i >>= takeResult s >> pure dead
      BrIf i -> do
        rest <- pop s I32
        t <- label i
        giveMany t <$> takeResult rest t
      BrTable targets fallback -> do
        t <- label fallback
        forM_ targets $ \i -> do
          u <- label i
          unless (u == t) (Left BadBranchTable)
        pop s I32 >>= flip takeResult t >> pure dead
      _ -> case numeric op of
        Just (_,_,args,t) -> push (Just t) <$> foldM pop s (reverse args)
        Nothing -> Left (Unsupported op)
