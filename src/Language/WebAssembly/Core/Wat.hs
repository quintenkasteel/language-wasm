{-# LANGUAGE LambdaCase #-}

-- | Canonical folded text syntax for the indexed Core AST.
module Language.WebAssembly.Core.Wat (printCore, parseCore) where

import Control.Monad
import Data.List (stripPrefix)
import qualified Data.Map.Strict as M
import Data.Maybe
import qualified Data.Text as T
import qualified Data.Text.Encoding as UTF8
import GHC.Float (castWord32ToFloat, castWord64ToDouble)
import qualified Language.WebAssembly.AST as A
import Language.WebAssembly.Core.AST
import Language.WebAssembly.Core.Tree (renderTree)
import qualified Language.WebAssembly.Numeric as N
import Language.WebAssembly.Parser (Node (..), floatBits, parseModuleSyntax)
import Language.WebAssembly.Pretty (floating)
import qualified Language.WebAssembly.SIMD as V
import Text.Read (readMaybe)

type Result = Either String

form :: String -> [Node] -> Node
form k xs = L (A k : xs)

num :: (Show a) => a -> Node
num = A . show

heapNames :: [(Heap, String)]
heapNames =
  zip
    [Func, Extern, Any, EqRef, I31, StructRef, ArrayRef, Exn, None, NoExtern, NoFunc, NoExn]
    (words "func extern any eq i31 struct array exn none noextern nofunc noexn")

heap :: Heap -> Node
heap (Defined i) = num i
heap h = A (fromJust (lookup h heapNames))

ty :: Type -> Node
ty (Ref b h) = form "ref" ([A "null" | b] ++ [heap h])
ty t = A (T.unpack (T.toLower (T.pack (show t))))

mutable :: Bool -> Node -> Node
mutable True t = form "mut" [t]
mutable False t = t

field :: Field -> Node
field (Field s b) = mutable b $ case s of
  Value t -> ty t
  Packed8 -> A "i8"
  Packed16 -> A "i16"

decl :: String -> [Type] -> [Node]
decl _ [] = []
decl k ts = [form k (map ty ts)]

typeUse :: Index -> Node
typeUse i = form "type" [num i]

sub :: Sub -> Node
sub (Sub final is s) = form "type" [if final && null is then shape else form "sub" ([A "final" | final] ++ map num is ++ [shape])]
  where
    shape = case s of
      Function ps rs -> form "func" (decl "param" ps ++ decl "result" rs)
      Struct fs -> form "struct" [form "field" [field f] | f <- fs]
      Array f -> form "array" [field f]

limits :: Limits -> [Node]
limits (Limits wide lo hi) = [A "i64" | wide] ++ [num lo] ++ map num (maybeToList hi)

external :: External -> [Node] -> Node
external e more = case e of
  FunctionType i -> form "func" (typeUse i : more)
  TableType (Table t l) -> form "table" (limits l ++ [ty t] ++ more)
  MemoryType l -> form "memory" (limits l)
  GlobalType (Global t b) -> form "global" (mutable b (ty t) : more)
  TagType i -> form "tag" [typeUse i]

kinds :: [(Kind, String)]
kinds = zip [Functions .. Tags] (words "func table memory global tag")

unary :: [(Unary, String)]
unary = zip [minBound .. maxBound] (words "throw br br_if call return_call call_ref return_call_ref local.get local.set local.tee global.get global.set table.get table.set memory.size memory.grow ref.func br_on_null br_on_non_null")

bulk :: [(Bulk, String)]
bulk = zip [minBound .. maxBound] (words "memory.init data.drop memory.copy memory.fill table.init elem.drop table.copy table.grow table.size table.fill")

gc :: [(GC, String)]
gc = zip [minBound .. maxBound] (words "struct.new struct.new_default struct.get struct.get_s struct.get_u struct.set array.new array.new_default array.new_fixed array.new_data array.new_elem array.get array.get_s array.get_u array.set array.len array.fill array.copy array.init_data array.init_elem")

saturating :: [(Int, String)]
saturating = zip [0 ..] [a ++ ".trunc_sat_" ++ b ++ "_" ++ c | a <- ["i32", "i64"], b <- ["f32", "f64"], c <- ["s", "u"]]

simple :: [(Op, String)]
simple =
  zip
    [Unreachable, Nop, ThrowRef, Return, Drop, Select Nothing, RefIsNull, RefEq, RefAsNonNull, AnyConvertExtern, ExternConvertAny, RefI31, I31Get True, I31Get False]
    (words "unreachable nop throw_ref return drop select ref.is_null ref.eq ref.as_non_null any.convert_extern extern.convert_any ref.i31 i31.get_s i31.get_u")

bulkOrder :: Bulk -> [a] -> [a]
bulkOrder k = if k `elem` [MemoryInit, TableInit] then reverse else id

address :: Address -> [Node]
address (Address i a o) = [num i, A ("offset=" ++ show o), A ("align=" ++ show ((2 :: Integer) ^ a))]

handler :: Catch -> Node
handler (Catch r t l) = form (prefix ++ if r then "_ref" else "") (map num (maybeToList t) ++ [num l])
  where
    prefix = if isJust t then "catch" else "catch_all"

block :: BlockType -> [Node]
block Empty = []
block (Signature i) = [typeUse i]
block (Single t) = decl "result" [t]

op :: Op -> Node
op x = case x of
  Block t xs -> form "block" (block t ++ map op xs)
  Loop t xs -> form "loop" (block t ++ map op xs)
  If t xs ys -> form "if" (block t ++ [form "then" (map op xs), form "else" (map op ys)])
  TryTable t cs xs -> form "try_table" (block t ++ map handler cs ++ map op xs)
  Select (Just t) -> form "select" (decl "result" [t])
  Indexed k i -> named k unary [num i]
  BrTable ls i -> form "br_table" (map num (ls ++ [i]))
  Indirect b i j -> form (if b then "return_call_indirect" else "call_indirect") [num j, typeUse i]
  Access a addr -> let (key, _, _) = N.accessInfo a in form (T.unpack key) (address addr)
  Const32 i -> form "i32.const" [num i]
  Const64 i -> form "i64.const" [num i]
  Float32 w -> form "f32.const" [A (T.unpack (floating (castWord32ToFloat w) (toInteger w) 0x7fffff))]
  Float64 w -> form "f64.const" [A (T.unpack (floating (castWord64ToDouble w) (toInteger w) 0xfffffffffffff))]
  Numeric i -> let (_, key, _, _) = fromJust (N.numeric i) in form (T.unpack key) []
  Saturate i -> named i saturating []
  Vector key a bs -> form (T.unpack key) (foldMap address a ++ [A "i8x16" | key == T.pack "v128.const"] ++ map num bs)
  RefNull h -> form "ref.null" [heap h]
  Bulk k is -> named k bulk (map num (bulkOrder k is))
  Managed k is -> named k gc (map num is)
  RefCast cast b h -> form (if cast then "ref.cast" else "ref.test") [ty (Ref b h)]
  BranchCast b i a h c j -> form (if b then "br_on_cast_fail" else "br_on_cast") [num i, ty (Ref a h), ty (Ref c j)]
  _ -> named x simple []
  where
    named k names = form (fromJust (lookup k names))

printCore :: Module -> Result T.Text
printCore m | any (\(Body ls _) -> sum (map (toInteger . fst) ls) > 1000000) (bodies m) = Left "too many locals to expand as WAT"
printCore m =
  renderTree $
    form "module" $
      map (form "rec" . map sub) (groups m)
        ++ [form "import" [str a, str b, external e []] | (a, b, e) <- imports m]
        ++ [external (TableType t) (maybe [] (map op) xs) | (t, xs) <- tables m]
        ++ [external (MemoryType l) [] | l <- memories m]
        ++ [external (TagType i) [] | i <- tags m]
        ++ [external (GlobalType g) (map op xs) | (g, xs) <- globals m]
        ++ [external (FunctionType i) (decl "local" (concatMap (uncurry replicate) ls) ++ map op xs) | (i, Body ls xs) <- zip (functions m) (bodies m)]
        ++ [form "export" [str k, form (fromJust (lookup kind kinds)) [num i]] | (k, kind, i) <- exports m]
        ++ [form "start" [num i] | i <- maybeToList (start m)]
        ++ [form "elem" (mode "table" md ++ [ty t] ++ map (form "item" . map op) es) | Element md t es <- elements m]
        ++ [form "data" (mode "memory" md ++ [Q bytes]) | (md, bytes) <- segments m]
        ++ [form "@custom" [str k, Q bs] | (k, bs) <- custom m]
  where
    str = Q . UTF8.encodeUtf8
    mode _ Passive = []
    mode _ Declarative = [A "declare"]
    mode key (Active i xs) = [form key [num i], form "offset" (map op xs)]

lookupKey :: String -> [(a, String)] -> Maybe a
lookupKey key xs = lookup key [(k, v) | (v, k) <- xs]

readNum :: Node -> Result Integer
readNum (A s) | Just i <- readMaybe s = pure i
readNum _ = Left "expected integer"

index :: Node -> Result Index
index n = do
  i <- readNum n
  unless (i >= 0 && i < 4294967296) (Left "index overflow")
  pure (fromInteger i)

readHeap :: Node -> Result Heap
readHeap (A s) | Just h <- lookupKey s heapNames = pure h
readHeap i = Defined <$> index i

readType :: Node -> Result Type
readType (L [A "ref", A "null", h]) = Ref True <$> readHeap h
readType (L [A "ref", h]) = Ref False <$> readHeap h
readType (A k)
  | Just t <- lookup k (zip (words "i32 i64 f32 f64 v128") [I32, I64, F32, F64, V128]) = pure t
  | Just h <- lookupKey k [(v, n ++ "ref") | (v, n) <- heapNames] = pure (Ref True h)
readType _ = Left "value type"

mutability :: Node -> (Node, Bool)
mutability (L [A "mut", t]) = (t, True)
mutability t = (t, False)

readField :: Node -> Result Field
readField n = do
  let (t, b) = mutability n
  st <- case t of
    A "i8" -> pure Packed8
    A "i16" -> pure Packed16
    _ -> Value <$> readType t
  pure (Field st b)

isForm :: String -> Node -> Bool
isForm k (L (A key : _)) = k == key
isForm _ _ = False

readDecl :: String -> [Node] -> Result ([Type], [Node])
readDecl k xs = do
  let (ds, rest) = span (isForm k) xs
  ts <- mapM readType (concat [ns | L (_ : ns) <- ds])
  pure (ts, rest)

readShape :: Node -> Result Shape
readShape (L (A "func" : xs)) = do
  (ps, rest) <- readDecl "param" xs
  (rs, end) <- readDecl "result" rest
  unless (null end) (Left "function signature")
  pure (Function ps rs)
readShape (L (A "struct" : xs)) = Struct . concat <$> mapM fields xs
  where
    fields (L (A "field" : fs)) = mapM readField fs
    fields _ = Left "struct fields"
readShape (L [A "array", f]) = Array <$> readField f
readShape _ = Left "composite type"

readSub :: Node -> Result Sub
readSub (L [A "type", L (A "sub" : xs)]) = case reverse xs of
  [] -> Left "missing composite type"
  s : rest ->
    let (final, indices) = case reverse rest of
          A "final" : ps -> (True, ps)
          ps -> (False, ps)
     in Sub final <$> mapM index indices <*> readShape s
readSub (L [A "type", s]) = Sub True [] <$> readShape s
readSub _ = Left "type declaration"

readLimits :: [Node] -> Result (Limits, [Node])
readLimits xs = do
  let (wide, ns) = case xs of
        A "i64" : ys -> (True, ys)
        A "i32" : ys -> (False, ys)
        _ -> (False, xs)
  case ns of
    lo : hi : rest | Right n <- readNum hi -> (\v -> (Limits wide v (Just n), rest)) <$> readNum lo
    lo : rest -> (\v -> (Limits wide v Nothing, rest)) <$> readNum lo
    _ -> Left "limits"

readExternal :: Node -> Result (External, [Node])
readExternal (L (A "func" : L [A "type", i] : xs)) = (\j -> (FunctionType j, xs)) <$> index i
readExternal (L [A "tag", L [A "type", i]]) = (\j -> (TagType j, [])) <$> index i
readExternal (L (A "memory" : xs)) = do
  (l, rest) <- readLimits xs
  pure (MemoryType l, rest)
readExternal (L (A "table" : xs)) = do
  (l, rest) <- readLimits xs
  case rest of
    t : ys -> (\r -> (TableType (Table r l), ys)) <$> readType t
    _ -> Left "table type"
readExternal (L (A "global" : t : xs)) = do
  let (r, b) = mutability t
  v <- readType r
  pure (GlobalType (Global v b), xs)
readExternal _ = Left "external type"

readAddress :: [Node] -> Result (Address, [Node])
readAddress (i : A off : A align : rest)
  | Just o <- stripPrefix "offset=" off >>= readMaybe,
    Just a <- stripPrefix "align=" align >>= readMaybe,
    Just e <- lookup a [((2 :: Integer) ^ n, n) | n <- [0 .. 63 :: Int]] =
      (\j -> (Address j e o, rest)) <$> index i
readAddress _ = Left "memory argument"

readBlock :: [Node] -> Result (BlockType, [Node])
readBlock (L [A "type", i] : xs) = (\j -> (Signature j, xs)) <$> index i
readBlock (L [A "result", t] : xs) = (\r -> (Single r, xs)) <$> readType t
readBlock xs = pure (Empty, xs)

readCatch :: Node -> Result Catch
readCatch (L [A k, t, l]) | k `elem` ["catch", "catch_ref"] = Catch (k == "catch_ref") <$> (Just <$> index t) <*> index l
readCatch (L [A k, l]) | k `elem` ["catch_all", "catch_all_ref"] = Catch (k == "catch_all_ref") Nothing <$> index l
readCatch _ = Left "handler"

readRef :: Node -> Result (Bool, Heap)
readRef t =
  readType t >>= \case
    Ref b h -> Right (b, h)
    _ -> Left "reference type"

readOp :: Node -> Result Op
readOp (L (A k : xs))
  | null xs, Just x <- lookupKey k simple = pure x
  | [i] <- xs, Just c <- lookupKey k unary = Indexed c <$> index i
  | Just c <- lookupKey k bulk = Bulk c . bulkOrder c <$> mapM index xs
  | Just c <- lookupKey k gc = Managed c <$> mapM index xs
  | null xs, Just c <- lookupKey k saturating = pure (Saturate c)
  | null xs, Just c <- M.lookup key N.byName = pure (Numeric c)
  | Just a <- lookup key accesses = do
      (addr, rest) <- readAddress xs
      unless (null rest) (Left "extra address operands")
      pure (Access a addr)
  | Just v <- M.lookup key V.byMnemonic = do
      (a, rest) <-
        if isNothing (V.alignment v)
          then pure (Nothing, xs)
          else do (addr, rs) <- readAddress xs; pure (Just addr, rs)
      lanes <- case (k, rest) of
        ("v128.const", A "i8x16" : ns) -> pure ns
        ("v128.const", _) -> Left "vector format"
        _ -> pure rest
      ns <- mapM index lanes
      unless (all (< 256) ns) (Left "byte overflow")
      pure (Vector key a (map fromIntegral ns))
  | otherwise = case (k, xs) of
      ("block", _) -> control Block
      ("loop", _) -> control Loop
      ("if", _) -> do
        (t, rest) <- readBlock xs
        case rest of
          [L (A "then" : yes), L (A "else" : no)] -> If t <$> mapM readOp yes <*> mapM readOp no
          _ -> Left "if arms"
      ("try_table", _) -> do
        (t, rest) <- readBlock xs
        let (cs, body) = span (\x -> any (\n -> isForm n x) ["catch", "catch_ref", "catch_all", "catch_all_ref"]) rest
        TryTable t <$> mapM readCatch cs <*> mapM readOp body
      ("select", [L [A "result", t]]) -> Select . Just <$> readType t
      ("br_table", _ : _) -> BrTable <$> mapM index (init xs) <*> index (last xs)
      (_, [j, L [A "type", i]]) | k `elem` ["call_indirect", "return_call_indirect"] -> Indirect (k == "return_call_indirect") <$> index i <*> index j
      ("i32.const", [i]) -> Const32 <$> readNum i
      ("i64.const", [i]) -> Const64 <$> readNum i
      ("f32.const", [A v]) -> Float32 . fromInteger <$> floatBits 32 v
      ("f64.const", [A v]) -> Float64 . fromInteger <$> floatBits 64 v
      ("ref.null", [h]) -> RefNull <$> readHeap h
      (_, [r]) | k `elem` ["ref.cast", "ref.test"] -> uncurry (RefCast (k == "ref.cast")) <$> readRef r
      (_, [i, r, s]) | k `elem` ["br_on_cast", "br_on_cast_fail"] -> do
        (a, h) <- readRef r
        (b, j) <- readRef s
        l <- index i
        pure (BranchCast (k == "br_on_cast_fail") l a h b j)
      _ -> Left ("instruction " ++ k)
  where
    key = T.pack k
    accesses = [(n, a) | a <- [minBound .. maxBound :: A.Access], let (n, _, _) = N.accessInfo a]
    control build = do
      (t, rest) <- readBlock xs
      build t <$> mapM readOp rest
readOp _ = Left "expected folded instruction"

readMode :: String -> [Node] -> Result (Mode, [Node])
readMode "table" (A "declare" : xs) = pure (Declarative, xs)
readMode k (L [A n, i] : L (A "offset" : xs) : rest) | k == n = do
  md <- Active <$> index i <*> mapM readOp xs
  pure (md, rest)
readMode _ xs = pure (Passive, xs)

parseCore :: T.Text -> Result Module
parseCore text = do
  tree <- either (Left . show) Right (parseModuleSyntax (T.unpack text))
  case tree of
    L (A "module" : ns) -> do
      m <- foldM add emptyModule ns
      pure m {dataCount = if any needsData ns then Just (length (segments m)) else Nothing}
    _ -> Left "expected module"
  where
    needsData (L (A k : xs)) = k `elem` ["memory.init", "data.drop", "array.new_data", "array.init_data"] || any needsData xs
    needsData _ = False
    name = either (const (Left "invalid UTF-8")) Right . UTF8.decodeUtf8'
    readOps [] = pure []
    readOps (A k : v : rest)
      | k `elem` (words "i32.const i64.const f32.const f64.const ref.null" ++ map snd unary) =
          (:) <$> readOp (form k [v]) <*> readOps rest
    readOps (A k : rest) = (:) <$> readOp (form k []) <*> readOps rest
    readOps (x : rest) = (:) <$> readOp x <*> readOps rest
    item (L (A "item" : xs)) = mapM readOp xs
    item _ = Left "element initializer"
    add m node = case node of
      L (A "rec" : xs) -> do
        g <- mapM readSub xs
        pure m {groups = groups m ++ [g]}
      L (A "type" : _) -> do
        t <- readSub node
        pure m {groups = groups m ++ [[t]]}
      L [A "@custom", Q k, Q bs] -> do
        n <- name k
        pure m {custom = custom m ++ [(n, bs)]}
      L [A "import", Q a, Q b, e] -> do
        unless (null (functions m) && null (tables m) && null (memories m) && null (globals m) && null (tags m)) (Left "late import")
        (ext, rest) <- readExternal e
        unless (null rest) (Left "import body")
        x <- name a
        y <- name b
        pure m {imports = imports m ++ [(x, y, ext)]}
      L [A "export", Q k, L [A kind, i]] | Just t <- lookupKey kind kinds -> do
        n <- name k
        j <- index i
        pure m {exports = exports m ++ [(n, t, j)]}
      L [A "start", i] | isNothing (start m) -> do
        j <- index i
        pure m {start = Just j}
      L (A "elem" : xs) -> do
        (md, rest) <- readMode "table" xs
        case rest of
          t : es -> do
            e <- Element md <$> readType t <*> mapM item es
            pure m {elements = elements m ++ [e]}
          _ -> Left "element type"
      L (A "data" : xs) -> do
        (md, rest) <- readMode "memory" xs
        case rest of
          [Q bs] -> pure m {segments = segments m ++ [(md, bs)]}
          _ -> Left "data payload"
      L (A k : xs)
        | k `elem` ["func", "tag"],
          not (any (isForm "type") xs) -> do
            (ps, rest) <- readDecl "param" xs
            (rs, body) <- readDecl "result" rest
            let i = length (concat (groups m))
                def = Sub True [] (Function ps rs)
            add m {groups = groups m ++ [[def]]} (form k (typeUse i : body))
      _ -> do
        (ext, xs) <- readExternal node
        case ext of
          FunctionType i -> do
            (ls, rest) <- readDecl "local" xs
            ops <- readOps rest
            pure m {functions = functions m ++ [i], bodies = bodies m ++ [Body [(1, t) | t <- ls] ops]}
          TableType t -> do
            e <- if null xs then pure Nothing else Just <$> mapM readOp xs
            pure m {tables = tables m ++ [(t, e)]}
          GlobalType g -> do
            e <- mapM readOp xs
            pure m {globals = globals m ++ [(g, e)]}
          MemoryType l | null xs -> pure m {memories = memories m ++ [l]}
          TagType i | null xs -> pure m {tags = tags m ++ [i]}
          _ -> Left "unexpected operands"
