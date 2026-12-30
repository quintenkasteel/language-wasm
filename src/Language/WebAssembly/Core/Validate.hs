{-# LANGUAGE LambdaCase #-}

module Language.WebAssembly.Core.Validate (validateCore) where

import Control.Monad
import qualified Data.IntSet as S
import qualified Data.Map.Strict as M
import Data.Maybe
import qualified Data.Set as Set
import qualified Language.WebAssembly.AST as A
import Language.WebAssembly.Core.AST
import qualified Language.WebAssembly.Numeric as N
import qualified Language.WebAssembly.SIMD as V

type Check = Either String

type Stack = ([Maybe Type], Bool, S.IntSet)

ensure :: Bool -> String -> Check ()
ensure p e = unless p (Left e)

at :: [a] -> Index -> Check a
at xs i
  | i >= 0, x : _ <- drop i xs = Right x
  | otherwise = Left ("unknown index " ++ show i)

-- Intern entire recursion groups, replacing internal references with
-- relative positions and external references with their canonical identity.
canonical :: [Group] -> [Index]
canonical = go M.empty []
  where
    go _ ids [] = ids
    go known ids (g : gs) = go (M.insert key base known) (ids ++ [base .. base + length g - 1]) gs
      where
        base = M.findWithDefault (length ids) key known
        ident i
          | i >= length ids = length ids - i - 1
          | otherwise = fromRightIndex (at ids i)
        fromRightIndex = either (const (-1)) id
        ty (Ref b (Defined i)) = Ref b (Defined (ident i))
        ty t = t
        field (Field (Value t) b) = Field (Value (ty t)) b
        field f = f
        shape (Function ps rs) = Function (map ty ps) (map ty rs)
        shape (Struct fs) = Struct (map field fs)
        shape (Array f) = Array (field f)
        key = [Sub b (map ident is) (shape s) | Sub b is s <- g]

defaultable :: Type -> Bool
defaultable (Ref False _) = False
defaultable _ = True

reference :: Type -> Bool
reference Ref {} = True
reference _ = False

unpack :: Storage -> Type
unpack (Value t) = t
unpack _ = I32

scalar :: A.ValueType -> Type
scalar t = case t of
  A.I32 -> I32
  A.I64 -> I64
  A.F32 -> F32
  A.F64 -> F64
  _ -> V128

width :: Limits -> Type
width (Limits wide _ _) = if wide then I64 else I32

validateCore :: Module -> Check ()
validateCore m = do
  ensure (length (functions m) == length (bodies m)) "code count"
  forM_ (dataCount m) $ \n -> ensure (n == length (segments m)) "data count"
  zipWithM_ checkGroup (scanl (+) 0 (map length (groups m))) (groups m)
  mapM_ signature fs
  forM_ ts $ \(Table t l) -> refType t >> checkLimits False l
  mapM_ (checkLimits True) ms
  forM_ gs $ \(Global t _) -> checkType t
  forM_ ks $ \i -> signature i >>= \(_, rs) -> ensure (null rs) "tag results"
  let names = [k | (k, _, _) <- exports m]
  ensure (Set.size (Set.fromList names) == length names) "duplicate export"
  forM_ (exports m) $ \(_, k, i) -> do
    n <- at [length fs, length ts, length ms, length gs, length ks] (fromEnum k)
    ensure (i >= 0 && i < n) "export index"
  forM_ (start m) $ \i -> func i >>= \s -> ensure (s == ([], [])) "start signature"
  forM_ (tables m) $ \(Table t _, e) -> maybe (ensure (defaultable t) "table initializer") (constant imported t) e
  forM_ (zip [imported ..] (globals m)) $ \(n, (Global t _, e)) -> constant n t e
  forM_ (elements m) $ \(Element md t xs) -> do
    refType t
    mapM_ (constant (length gs) t) xs
    case md of
      Active i e -> do
        Table r l <- at ts i
        ensure (sub t r) "element type"
        constant (length gs) (width l) e
      _ -> pure ()
  forM_ (segments m) $ \(md, _) -> case md of
    Declarative -> Left "declarative data"
    Passive -> pure ()
    Active i e -> at ms i >>= \l -> constant (length gs) (width l) e
  forM_ (zip (functions m) (bodies m)) $ \(i, Body ls xs) -> do
    (ps, rs) <- signature i
    mapM_ (checkType . snd) ls
    ensure (all ((>= 0) . fst) ls && sum (map (toInteger . fst) ls) + toInteger (length ps) < 4294967296) "local count"
    let local j
          | j < length ps = at ps j
          | otherwise = findLocal (j - length ps) ls
        findLocal _ [] = Left "local index"
        findLocal j ((n, t) : rest)
          | j < n = Right t
          | otherwise = findLocal (j - n) rest
    run local rs [rs] [] rs (S.fromList [0 .. length ps - 1]) xs
  where
    defs = concat (groups m)
    ids = canonical (groups m)
    im = [e | (_, _, e) <- imports m]
    fs = [i | FunctionType i <- im] ++ functions m
    ts = [t | TableType t <- im] ++ map fst (tables m)
    ms = [l | MemoryType l <- im] ++ memories m
    gs = [g | GlobalType g <- im] ++ map fst (globals m)
    ks = [k | TagType k <- im] ++ tags m
    imported = length gs - length (globals m)
    declared =
      S.fromList
        ( [i | (_, Functions, i) <- exports m]
            ++ [i | xs <- map snd (globals m) ++ mapMaybe snd (tables m) ++ concat [es | Element _ _ es <- elements m], Indexed RefFunc i <- xs]
        )
    checkLimits mem l@(Limits _ lo hi) = do
      let bound = if width l == I32 then 4294967296 else 18446744073709551616
          cap = if mem then bound `div` 65536 else bound - 1
      ensure (lo >= 0 && lo <= cap && maybe True (\n -> n >= lo && n <= cap) hi) "limits"
    shape i = at defs i >>= \(Sub _ _ s) -> pure s
    signature i =
      shape i >>= \case
        Function ps rs -> pure (ps, rs)
        _ -> Left "function type"
    func i = at fs i >>= signature
    tag i = at ks i >>= signature >>= pure . fst
    checkType = valid (length defs)
    valid n (Ref _ (Defined i)) = ensure (i >= 0 && i < n) "heap index"
    valid _ _ = pure ()
    refType t = ensure (reference t) "expected reference" >> checkType t
    checkGroup pos group = forM_ (zip [pos ..] group) $ \(i, Sub _ supers s) -> do
      let field (Field st _) = valid (pos + length group) (unpack st)
      case s of
        Function ps rs -> mapM_ (valid (pos + length group)) (ps ++ rs)
        Struct fields -> mapM_ field fields
        Array f -> field f
      ensure (length supers <= 1) "multiple supertypes"
      forM_ supers $ \j -> do
        ensure (j < i) "supertype order"
        Sub final _ parent <- at defs j
        ensure (not final && compatible s parent) "invalid subtype"
    compatible (Function ps rs) (Function qs ss) = matches qs ps && matches rs ss
    compatible (Struct xs) (Struct ys) = length xs >= length ys && and (zipWith fieldSub xs ys)
    compatible (Array x) (Array y) = fieldSub x y
    compatible _ _ = False
    fieldSub (Field x a) (Field y b) = a == b && storageSub x y && (not a || storageSub y x)
    storageSub (Value t) (Value r) = sub t r
    storageSub x y = x == y
    matches xs ys = length xs == length ys && and (zipWith sub xs ys)
    sub (Ref a h) (Ref b k) = (not a || b) && heapSub h k
    sub x y = x == y
    root (Defined i) = case shape i of
      Right Function {} -> Func
      Right Struct {} -> StructRef
      _ -> ArrayRef
    root h = h
    top h = case root h of
      Func -> Func
      NoFunc -> Func
      Extern -> Extern
      NoExtern -> Extern
      Exn -> Exn
      NoExn -> Exn
      _ -> Any
    bottom h = case top h of
      Func -> NoFunc
      Extern -> NoExtern
      Exn -> NoExn
      _ -> None
    heapSub h k | h == k || h == bottom k || top h == k = True
    heapSub (Defined i) (Defined j) =
      at ids i == at ids j || case at defs i of
        Right (Sub _ [p] _) | p < i -> heapSub (Defined p) (Defined j)
        _ -> False
    heapSub h k = root h == k || (k == EqRef && root h `elem` [StructRef, ArrayRef, I31])
    constant n t xs = do
      forM_ xs $ \case
        Const32 {} -> pure ()
        Const64 {} -> pure ()
        Float32 {} -> pure ()
        Float64 {} -> pure ()
        Vector key _ _ | Just v <- M.lookup key V.byMnemonic, V.opcode v == 12 -> pure ()
        RefNull {} -> pure ()
        Indexed RefFunc _ -> pure ()
        Indexed GlobalGet i -> do
          Global _ mut <- at gs i
          ensure (i < n && not mut) "constant global"
        Numeric op | op `elem` [A.I32Add, A.I32Sub, A.I32Mul, A.I64Add, A.I64Sub, A.I64Mul] -> pure ()
        Managed k _ | k `elem` [StructNew, StructDefault, ArrayNew, ArrayDefault, ArrayFixed] -> pure ()
        RefI31 -> pure ()
        AnyConvertExtern -> pure ()
        ExternConvertAny -> pure ()
        _ -> Left "constant expression"
      run (const (Left "local")) [] [] [] [t] S.empty xs
    pop :: Stack -> Check (Maybe Type, Stack)
    pop (a : xs, d, l) = Right (a, (xs, d, l))
    pop s@([], True, _) = Right (Nothing, s)
    pop _ = Left "stack underflow"
    takeType s t = do
      (v, s') <- pop s
      ensure (maybe True (\x -> sub x t) v) ("type mismatch " ++ show (v, t))
      pure s'
    consume s ps = foldM takeType s (reverse ps)
    push rs (xs, d, l) = (reverse (map Just rs) ++ xs, d, l)
    dead (_, _, l) = ([], True, l)
    run local results labels params returns initialized xs = do
      out <- foldM (step local results labels) (push params ([], False, initialized)) xs
      (rest, _, _) <- consume out returns
      ensure (null rest) "extra values"
    step local results labels s@(_, _, initialized) op = case op of
      Unreachable -> pure (dead s)
      Nop -> pure s
      Drop -> snd <$> pop s
      Return -> dead <$> consume s results
      ThrowRef -> dead <$> consume s [Ref True Exn]
      Const32 i -> signed 32 i I32
      Const64 i -> signed 64 i I64
      Float32 _ -> emit F32
      Float64 _ -> emit F64
      Numeric a -> case N.numeric a of
        Just (_, _, ps, r) -> apply (map scalar ps) [scalar r]
        _ -> Left "numeric opcode"
      Saturate i -> do
        ensure (i >= 0 && i < 8) "saturating conversion"
        apply [if i `mod` 4 < 2 then F32 else F64] [if i < 4 then I32 else I64]
      Block t body -> control False t [body] s
      Loop t body -> control True t [body] s
      If t yes no -> takeType s I32 >>= control False t [yes, no]
      TryTable t cs body -> do
        forM_ cs $ \(Catch r k l) -> do
          ps <- maybe (pure []) tag k
          target <- label l
          ensure (matches (ps ++ [Ref False Exn | r]) target) "catch signature"
        control False t [body] s
      Select (Just t) -> checkType t >> apply [t, t, I32] [t]
      Select Nothing -> do
        (a, s1) <- takeType s I32 >>= pop
        (b, (xs, d, l)) <- pop s1
        ensure (not (any reference (catMaybes [a, b])) && (isNothing a || isNothing b || a == b)) "select"
        pure (maybe b Just a : xs, d, l)
      BrTable ls i -> do
        s1 <- takeType s I32
        ps <- label i
        forM_ ls $ \j -> do
          qs <- label j
          ensure (length ps == length qs) "branch arity"
          void (consume s1 qs)
        dead <$> consume s1 ps
      Indexed k i -> case k of
        Throw -> tag i >>= fmap dead . consume s
        Br -> label i >>= fmap dead . consume s
        BrIf -> label i >>= \ps -> apply (ps ++ [I32]) ps
        Call -> func i >>= call False s
        TailCall -> func i >>= call True s
        CallRef -> refCall False i
        TailCallRef -> refCall True i
        LocalGet -> do
          t <- local i
          ensure (defaultable t || S.member i initialized) "uninitialized local"
          emit t
        LocalSet -> setLocal False i
        LocalTee -> setLocal True i
        GlobalGet -> at gs i >>= \(Global t _) -> emit t
        GlobalSet -> do
          Global t mut <- at gs i
          ensure mut "immutable global"
          takeType s t
        TableGet -> at ts i >>= \(Table t l) -> apply [width l] [t]
        TableSet -> at ts i >>= \(Table t l) -> apply [width l, t] []
        MemorySize -> at ms i >>= emit . width
        MemoryGrow -> at ms i >>= \l -> apply [width l] [width l]
        RefFunc -> do
          ensure (S.member i declared) "undeclared function"
          at fs i >>= emit . Ref False . Defined
        BrOnNull -> do
          (r, s1) <- popRef
          ps <- label i
          s2 <- consume s1 ps
          pure (maybe (unknownIf r (push ps s2)) (\(_, h) -> push (ps ++ [Ref False h]) s2) r)
        BrOnNonNull -> do
          (r, s1) <- popRef
          ps <- label i
          ensure (not (null ps) && reference (last ps)) "branch reference"
          forM_ r $ \(_, h) -> ensure (sub (Ref False h) (last ps)) "branch target"
          push (init ps) <$> consume s1 (init ps)
      Indirect tailCall i j -> do
        Table t l <- at ts j
        ensure (sub t (Ref True Func)) "indirect table"
        s1 <- takeType s (width l)
        signature i >>= call tailCall s1
      Access a addr -> do
        let (_, v, align) = N.accessInfo a
        w <- memory addr (fromIntegral align)
        if a >= A.Store32 then apply [w, scalar v] [] else apply [w] [scalar v]
      Vector key a bytes -> do
        v <- maybe (Left "vector opcode") pure (M.lookup key V.byMnemonic)
        ensure (length bytes == V.immediateCount v && all ((< V.laneBound v) . fromIntegral) bytes) "lane"
        let ps = map scalar (V.inputs v)
        args <- case (a, V.alignment v) of
          (Just addr, Just align) -> (\w -> w : drop 1 ps) <$> memory addr (fromIntegral align)
          (Nothing, Nothing) -> pure ps
          _ -> Left "vector address"
        apply args (map scalar (maybeToList (V.output v)))
      RefNull h -> checkType (Ref True h) >> emit (Ref True h)
      RefIsNull -> push [I32] . snd <$> popRef
      RefEq -> apply [Ref True EqRef, Ref True EqRef] [I32]
      RefAsNonNull -> do
        (r, rest) <- popRef
        pure (maybe (unknownIf r rest) (\(_, h) -> push [Ref False h] rest) r)
      RefCast cast b h -> do
        checkType (Ref b h)
        apply [Ref True (top h)] [if cast then Ref b h else I32]
      BranchCast onFail l a h b j -> do
        let src = Ref a h
            dst = Ref b j
            diff = Ref (a && not b) h
            (taken, next) = if onFail then (diff, dst) else (dst, diff)
        mapM_ checkType [src, dst]
        ensure (sub dst src) "cast subtype"
        ps <- label l
        ensure (not (null ps) && sub taken (last ps)) "cast target"
        apply (init ps ++ [src]) (init ps ++ [next])
      AnyConvertExtern -> convert Extern Any
      ExternConvertAny -> convert Any Extern
      RefI31 -> apply [I32] [Ref False I31]
      I31Get _ -> apply [Ref True I31] [I32]
      Bulk k is -> case (k, is) of
        (MemoryInit, [d, i]) -> dataIndex d >> at ms i >>= \l -> apply [width l, I32, I32] []
        (DataDrop, [d]) -> dataIndex d >> pure s
        (MemoryCopy, [i, j]) -> do
          a <- width <$> at ms i
          b <- width <$> at ms j
          apply [a, b, min a b] []
        (MemoryFill, [i]) -> at ms i >>= \l -> apply [width l, I32, width l] []
        (TableInit, [e, i]) -> do
          Table t l <- at ts i
          elementIndex e t
          apply [width l, I32, I32] []
        (ElemDrop, [e]) -> at (elements m) e >> pure s
        (TableCopy, [i, j]) -> do
          Table t a <- at ts i
          Table r b <- at ts j
          ensure (sub r t) "table copy"
          apply [width a, width b, min (width a) (width b)] []
        (TableGrow, [i]) -> at ts i >>= \(Table t l) -> apply [t, width l] [width l]
        (TableSize, [i]) -> at ts i >>= \(Table _ l) -> emit (width l)
        (TableFill, [i]) -> at ts i >>= \(Table t l) -> apply [width l, t, width l] []
        _ -> Left "bulk operands"
      Managed k is -> case (k, is) of
        (ArrayLen, []) -> apply [Ref True ArrayRef] [I32]
        (StructNew, [i]) -> fields i >>= \xs -> apply (map fieldType xs) [new i]
        (StructDefault, [i]) -> fields i >>= mapM_ defaultField >> emit (new i)
        (StructSet, [i, j]) -> do
          f <- fields i >>= flip at j
          mutable f
          apply [obj i, fieldType f] []
        (_, [i, j]) | k `elem` [StructGet, StructGetS, StructGetU] -> do
          f <- fields i >>= flip at j
          getter k f [obj i]
        (ArrayNew, [i]) -> array i >>= \f -> apply [fieldType f, I32] [new i]
        (ArrayDefault, [i]) -> array i >>= defaultField >> apply [I32] [new i]
        (ArrayFixed, [i, n]) -> do
          f <- array i
          ensure (n >= 0 && n <= 4294967295) "array size"
          let (xs, d, _) = s
          ensure (d || n <= length xs) "array values"
          apply (replicate (min n (length xs)) (fieldType f)) [new i]
        (_, [i]) | k `elem` [ArrayGet, ArrayGetS, ArrayGetU] -> array i >>= \f -> getter k f [obj i, I32]
        (ArraySet, [i]) -> array i >>= \f -> mutable f >> apply [obj i, I32, fieldType f] []
        (ArrayFill, [i]) -> array i >>= \f -> mutable f >> apply [obj i, I32, fieldType f, I32] []
        (ArrayCopy, [i, j]) -> do
          f@(Field a _) <- array i
          Field b _ <- array j
          mutable f
          ensure (storageSub b a) "array copy"
          apply [obj i, I32, obj j, I32, I32] []
        (_, [i, j]) | k `elem` [ArrayInitData, ArrayInitElem, ArrayData, ArrayElem] -> do
          f <- array i
          if k `elem` [ArrayData, ArrayInitData]
            then dataIndex j >> ensure (not (reference (fieldType f))) "numeric array"
            else elementIndex j (fieldType f)
          if k `elem` [ArrayData, ArrayElem]
            then apply [I32, I32] [new i]
            else mutable f >> apply [obj i, I32, I32, I32] []
        _ -> Left "managed operands"
      where
        emit t = pure (push [t] s)
        signed :: Int -> Integer -> Type -> Check Stack
        signed bits i t = ensure (i >= negate bound && i < bound) "integer range" >> emit t
          where
            bound = 2 ^ (bits - 1)
        apply ps rs = push rs <$> consume s ps
        label = at labels
        control loop t branches input = do
          (ps, rs) <- case t of
            Empty -> pure ([], [])
            Single r -> checkType r >> pure ([], [r])
            Signature i -> signature i
          rest <- consume input ps
          let target = if loop then ps else rs
          mapM_ (run local results (target : labels) ps rs initialized) branches
          pure (push rs rest)
        call tailCall input (ps, rs) = do
          rest <- consume input ps
          if tailCall
            then ensure (matches rs results) "tail results" >> pure (dead rest)
            else pure (push rs rest)
        refCall tailCall i = do
          sig <- signature i
          rest <- takeType s (Ref True (Defined i))
          call tailCall rest sig
        setLocal tee i = do
          t <- local i
          (xs, d, l) <- takeType s t
          pure (push [t | tee] (xs, d, S.insert i l))
        memory (Address i a o) align = do
          l <- at ms i
          ensure (a >= 0 && a <= align && o >= 0 && o < (if width l == I32 then 4294967296 else 18446744073709551616)) "memory argument"
          pure (width l)
        popRef = do
          (r, rest) <- pop s
          case r of
            Nothing -> pure (Nothing, rest)
            Just (Ref b h) -> pure (Just (b, h), rest)
            _ -> Left "expected reference"
        unknownIf Nothing (xs, d, l) = (Nothing : xs, d, l)
        unknownIf _ rest = rest
        convert src dst = do
          (r, rest) <- popRef
          ensure (maybe True ((== src) . top . snd) r) "conversion"
          pure (push [Ref (maybe False fst r) dst] rest)
        dataIndex d = ensure (d >= 0 && maybe False (d <) (dataCount m)) "data index"
        elementIndex e t = at (elements m) e >>= \(Element _ r _) -> ensure (sub r t) "element index"
        obj = Ref True . Defined
        new = Ref False . Defined
        array i =
          shape i >>= \case
            Array f -> pure f
            _ -> Left "expected array"
        fields i =
          shape i >>= \case
            Struct xs -> pure xs
            _ -> Left "expected struct"
        fieldType (Field st _) = unpack st
        defaultField f = ensure (defaultable (fieldType f)) "non-defaultable"
        mutable (Field _ mut) = ensure mut "immutable field"
        getter k (Field st _) ps = do
          let packed = case st of
                Value _ -> False
                _ -> True
          ensure (packed == (k /= StructGet && k /= ArrayGet)) "packed field"
          apply ps [unpack st]
