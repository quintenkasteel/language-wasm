module Language.WebAssembly.Core.Codec (decodeCore, encodeCore, bulkArity, gcArity) where

import Control.Monad
import Data.Binary.Get hiding (label)
import Data.Bits
import qualified Data.ByteString as B
import Data.ByteString.Builder
import qualified Data.ByteString.Lazy as L
import Data.List (elemIndex)
import qualified Data.Map.Strict as M
import Data.Maybe
import qualified Data.Text.Encoding as T
import Data.Word
import Language.WebAssembly.Core.AST
import Language.WebAssembly.Decode (expect, leb, name, vec)
import qualified Language.WebAssembly.Numeric as N
import qualified Language.WebAssembly.SIMD as V

idx :: Get Index
idx = fromInteger <$> leb False 32

flag :: Get Bool
flag = do
  b <- getWord8
  when (b > 1) (fail "invalid flag")
  pure (b == 1)

abstract :: [(Word8, Heap)]
abstract = zip [0x69 .. 0x74] [Exn, ArrayRef, StructRef, I31, EqRef, Any, Extern, Func, None, NoExtern, NoFunc, NoExn]

heap :: Get Heap
heap = do
  b <- lookAhead getWord8
  case lookup b abstract of
    Just h -> getWord8 >> pure h
    Nothing -> do
      x <- leb True 33
      when (x < 0) (fail "bad heap type")
      pure (Defined (fromInteger x))

val :: Get Type
val = do
  b <- lookAhead getWord8
  case b of
    127 -> getWord8 >> pure I32
    126 -> getWord8 >> pure I64
    125 -> getWord8 >> pure F32
    124 -> getWord8 >> pure F64
    123 -> getWord8 >> pure V128
    99 -> getWord8 >> Ref True <$> heap
    100 -> getWord8 >> Ref False <$> heap
    _
      | isJust (lookup b abstract) -> Ref True <$> heap
      | otherwise -> fail "invalid value type"

field :: Get Field
field = do
  b <- lookAhead getWord8
  s <- case b of
    120 -> getWord8 >> pure Packed8
    119 -> getWord8 >> pure Packed16
    _ -> Value <$> val
  Field s <$> flag

sub :: Get Sub
sub = do
  b <- lookAhead getWord8
  parents <- if b == 79 || b == 80 then getWord8 >> vec idx else pure []
  k <- getWord8
  Sub (b /= 80) parents <$> case k of
    96 -> Function <$> vec val <*> vec val
    95 -> Struct <$> vec field
    94 -> Array <$> field
    _ -> fail "invalid composite type"

group :: Get Group
group = lookAhead getWord8 >>= \b -> if b == 78 then getWord8 >> vec sub else (: []) <$> sub

limits :: Get Limits
limits = do
  b <- getWord8
  unless (b `elem` [0, 1, 4, 5]) (fail "bad limits")
  let wide = b >= 4
      n = leb False (if wide then 64 else 32)
  Limits wide <$> n <*> optionalIf (odd b) n

optionalIf :: Bool -> Get a -> Get (Maybe a)
optionalIf t p = if t then Just <$> p else pure Nothing

table :: Get Table
table = Table <$> val <*> limits

tableDef :: Get (Table, Maybe Expr)
tableDef = do
  b <- lookAhead getWord8
  when (b == 64) (skip 1 >> expect 0)
  (,) <$> table <*> optionalIf (b == 64) expr

global :: Get Global
global = Global <$> val <*> flag

tag :: Get Index
tag = expect 0 >> idx

kind :: Get Kind
kind = do
  b <- getWord8
  when (b > 4) (fail "external kind")
  pure (toEnum (fromIntegral b))

external :: Get External
external =
  kind >>= \k -> case k of
    Functions -> FunctionType <$> idx
    Tables -> TableType <$> table
    Memories -> MemoryType <$> limits
    Globals -> GlobalType <$> global
    Tags -> TagType <$> tag

mode :: Index -> Get Mode
mode 0 = Active 0 <$> expr
mode 1 = pure Passive
mode 2 = Active <$> idx <*> expr
mode 3 = pure Declarative
mode _ = fail "invalid mode"

element :: Get Element
element = do
  b <- idx
  when (b > 7) (fail "invalid element")
  m <- mode (b .&. 3)
  t <- case b of
    0 -> pure (Ref False Func)
    4 -> pure (Ref True Func)
    _
      | b < 4 -> expect 0 >> pure (Ref False Func)
      | otherwise -> val
  Element m t <$> vec (if b < 4 then (: []) . Indexed RefFunc <$> idx else expr)

segment :: Get (Mode, B.ByteString)
segment = do
  b <- idx
  when (b > 2) (fail "invalid data mode")
  (,) <$> mode b <*> (idx >>= getByteString)

blockType :: Get BlockType
blockType = do
  b <- lookAhead getWord8
  if b == 64
    then getWord8 >> pure Empty
    else
      if b >= 0x63 && b < 128
        then Single <$> val
        else do
          n <- leb True 33
          when (n < 0) (fail "block type")
          pure (Signature (fromInteger n))

address :: Get Address
address = do
  b <- idx
  when (b >= 128) (fail "invalid memarg")
  Address <$> (if b >= 64 then idx else pure 0) <*> pure (b .&. 63) <*> leb False 64

unary :: [(Word8, Unary)]
unary = zip ([8, 12, 13, 16, 18, 20, 21] ++ [32 .. 38] ++ [63, 64, 210, 213, 214]) [minBound .. maxBound]

bulkArity :: Bulk -> Int
bulkArity k = if k `elem` [MemoryInit, MemoryCopy, TableInit, TableCopy] then 2 else 1

gcArity :: GC -> Int
gcArity ArrayLen = 0
gcArity k
  | k `elem` [StructGet, StructGetS, StructGetU, StructSet, ArrayFixed, ArrayData, ArrayElem, ArrayCopy, ArrayInitData, ArrayInitElem] = 2
  | otherwise = 1

expr :: Get Expr
expr = nested 0

nested :: Int -> Get Expr
nested n = sequenceOps n False >>= pure . fst

sequenceOps :: Int -> Bool -> Get (Expr, Bool)
sequenceOps n allowElse
  | n > 1024 = fail "nesting limit"
  | otherwise = go []
  where
    go acc = do
      b <- getWord8
      case b of
        11 -> pure (reverse acc, False)
        5 | allowElse -> pure (reverse acc, True)
        _ -> op (n + 1) b >>= \o -> go (o : acc)

handler :: Get Catch
handler = do
  b <- getWord8
  when (b > 3) (fail "invalid catch")
  Catch (odd b) <$> optionalIf (b < 2) idx <*> idx

op :: Int -> Word8 -> Get Op
op n b
  | Just k <- lookup b unary = Indexed k <$> idx
  | Just i <- M.lookup b N.byCode = pure (Numeric i)
  | b >= 40 && b <= 62 = Access (toEnum (fromIntegral b - 40)) <$> address
  | otherwise = case b of
      0 -> pure Unreachable
      1 -> pure Nop
      2 -> Block <$> blockType <*> nested n
      3 -> Loop <$> blockType <*> nested n
      4 -> do
        t <- blockType
        (xs, more) <- sequenceOps n True
        If t xs <$> if more then nested n else pure []
      10 -> pure ThrowRef
      14 -> BrTable <$> vec idx <*> idx
      15 -> pure Return
      17 -> Indirect False <$> idx <*> idx
      19 -> Indirect True <$> idx <*> idx
      26 -> pure Drop
      27 -> pure (Select Nothing)
      28 -> do
        ts <- vec val
        case ts of
          [t] -> pure (Select (Just t))
          _ -> fail "select arity"
      31 -> TryTable <$> blockType <*> vec handler <*> nested n
      65 -> Const32 <$> leb True 32
      66 -> Const64 <$> leb True 64
      67 -> Float32 <$> getWord32le
      68 -> Float64 <$> getWord64le
      208 -> RefNull <$> heap
      209 -> pure RefIsNull
      211 -> pure RefEq
      212 -> pure RefAsNonNull
      251 -> do
        c <- idx
        case c of
          _
            | c < 20 -> let k = toEnum c in Managed k <$> replicateM (gcArity k) idx
            | c < 24 -> RefCast (c >= 22) (odd c) <$> heap
            | c < 26 -> do
                f <- getWord8
                when (f > 3) (fail "cast flags")
                BranchCast (odd c) <$> idx <*> pure (odd f) <*> heap <*> pure (f >= 2) <*> heap
          26 -> pure AnyConvertExtern
          27 -> pure ExternConvertAny
          28 -> pure RefI31
          29 -> pure (I31Get True)
          30 -> pure (I31Get False)
          _ -> fail "gc opcode"
      252 -> do
        c <- idx
        if c < 8
          then pure (Saturate c)
          else
            if c > 17
              then fail "bulk opcode"
              else let k = toEnum (c - 8) in Bulk k <$> replicateM (bulkArity k) idx
      253 -> do
        c <- idx
        case M.lookup (fromIntegral c) V.byOpcode of
          Nothing -> fail "vector opcode"
          Just (key, v) -> Vector key <$> optionalIf (isJust (V.alignment v)) address <*> replicateM (V.immediateCount v) getWord8
      _ -> fail ("unknown opcode " ++ show b)

sized :: Get a -> Get a
sized p = idx >>= flip isolate p

body :: Get Body
body = sized (Body <$> vec ((,) <$> idx <*> val) <*> expr)

header :: B.ByteString
header = B.pack [0, 97, 115, 109, 1, 0, 0, 0]

decodeCore :: B.ByteString -> Either String Module
decodeCore bs = case runGetOrFail parser (L.fromStrict bs) of
  Left (_, i, e) -> Left (show i ++ ": " ++ e)
  Right (_, _, m) -> Right m
  where
    parser = do
      h <- getByteString 8
      unless (h == header) (fail "bad header")
      go emptyModule (-1)
    go m prev = do
      done <- isEmpty
      if done
        then pure m
        else do
          b <- getWord8
          rank <-
            maybe (fail "bad section") pure (elemIndex b [1, 2, 3, 4, 5, 13, 6, 7, 8, 9, 12, 10, 11])
              `orCustom` b
          when (b /= 0 && rank <= prev) (fail "section order")
          m' <- sized $ case b of
            0 -> do
              k <- name
              bytes <- L.toStrict <$> getRemainingLazyByteString
              pure m {custom = custom m ++ [(k, bytes)]}
            1 -> (\x -> m {groups = x}) <$> vec group
            2 -> (\x -> m {imports = x}) <$> vec ((,,) <$> name <*> name <*> external)
            3 -> (\x -> m {functions = x}) <$> vec idx
            4 -> (\x -> m {tables = x}) <$> vec tableDef
            5 -> (\x -> m {memories = x}) <$> vec limits
            13 -> (\x -> m {tags = x}) <$> vec tag
            6 -> (\x -> m {globals = x}) <$> vec ((,) <$> global <*> expr)
            7 -> (\x -> m {exports = x}) <$> vec ((,,) <$> name <*> kind <*> idx)
            8 -> (\x -> m {start = Just x}) <$> idx
            9 -> (\x -> m {elements = x}) <$> vec element
            12 -> (\x -> m {dataCount = Just x}) <$> idx
            10 -> (\x -> m {bodies = x}) <$> vec body
            _ -> (\x -> m {segments = x}) <$> vec segment
          go m' (if b == 0 then prev else rank)
    orCustom p b = if b == 0 then pure (-1) else p

number :: Bool -> Integer -> Builder
number signed x
  | (signed && x >= (-64) && x < 64) || (not signed && x < 128) = word8 (fromIntegral x .&. 127)
  | otherwise = word8 (fromIntegral x .|. 128) <> number signed (shiftR x 7)

u :: (Integral a) => a -> Builder
u = number False . toInteger

byte :: Int -> Builder
byte = word8 . fromIntegral

bool :: Bool -> Builder
bool = byte . fromEnum

vector :: (a -> Builder) -> [a] -> Builder
vector f xs = u (length xs) <> foldMap f xs

size :: Builder -> Builder
size b = let bs = toLazyByteString b in u (L.length bs) <> lazyByteString bs

putHeap :: Heap -> Builder
putHeap (Defined i) = number True (toInteger i)
putHeap h = word8 (head [b | (b, t) <- abstract, t == h])

value :: Type -> Builder
value t = case t of
  I32 -> byte 127
  I64 -> byte 126
  F32 -> byte 125
  F64 -> byte 124
  V128 -> byte 123
  Ref nullable h -> byte (if nullable then 99 else 100) <> putHeap h

putField :: Field -> Builder
putField (Field s mut) = storage s <> bool mut
  where
    storage Packed8 = byte 120
    storage Packed16 = byte 119
    storage (Value t) = value t

putSub :: Sub -> Builder
putSub (Sub final supers shape) =
  prefix <> case shape of
    Function ps rs -> byte 96 <> vector value ps <> vector value rs
    Struct fs -> byte 95 <> vector putField fs
    Array f -> byte 94 <> putField f
  where
    prefix
      | final && null supers = mempty
      | otherwise = byte (if final then 79 else 80) <> vector u supers

putLimits :: Limits -> Builder
putLimits (Limits wide lo hi) = byte (4 * fromEnum wide + fromEnum (isJust hi)) <> u lo <> foldMap u hi

putTable :: Table -> Builder
putTable (Table t l) = value t <> putLimits l

putGlobal :: Global -> Builder
putGlobal (Global t m) = value t <> bool m

putExternal :: External -> Builder
putExternal e = case e of
  FunctionType i -> byte 0 <> u i
  TableType t -> byte 1 <> putTable t
  MemoryType l -> byte 2 <> putLimits l
  GlobalType g -> byte 3 <> putGlobal g
  TagType i -> byte 4 <> byte 0 <> u i

putBlock :: BlockType -> Builder
putBlock Empty = byte 64
putBlock (Single t) = value t
putBlock (Signature i) = number True (toInteger i)

putAddress :: Address -> Builder
putAddress (Address i a o) = (if i == 0 then u a else u (64 + a) <> u i) <> u o

putExpr :: Expr -> Builder
putExpr xs = foldMap putOp xs <> byte 11

putOp :: Op -> Builder
putOp x = case x of
  Unreachable -> byte 0
  Nop -> byte 1
  Block t xs -> byte 2 <> putBlock t <> putExpr xs
  Loop t xs -> byte 3 <> putBlock t <> putExpr xs
  If t xs ys -> byte 4 <> putBlock t <> foldMap putOp xs <> (if null ys then mempty else byte 5) <> putExpr ys
  TryTable t cs xs -> byte 31 <> putBlock t <> vector putCatch cs <> putExpr xs
  ThrowRef -> byte 10
  Return -> byte 15
  Drop -> byte 26
  Select Nothing -> byte 27
  Select (Just t) -> byte 28 <> byte 1 <> value t
  Indexed k i -> word8 (head [b | (b, j) <- unary, k == j]) <> u i
  BrTable ls i -> byte 14 <> vector u ls <> u i
  Indirect tailCall i j -> byte (if tailCall then 19 else 17) <> u i <> u j
  Access a addr -> byte (40 + fromEnum a) <> putAddress addr
  Const32 i -> byte 65 <> number True i
  Const64 i -> byte 66 <> number True i
  Float32 w -> byte 67 <> word32LE w
  Float64 w -> byte 68 <> word64LE w
  Numeric i -> let (b, _, _, _) = fromJust (N.numeric i) in word8 b
  Saturate i -> byte 252 <> u i
  Vector key a bs -> byte 253 <> u (V.opcode (V.byMnemonic M.! key)) <> foldMap putAddress a <> foldMap word8 bs
  RefNull h -> byte 208 <> putHeap h
  RefIsNull -> byte 209
  RefEq -> byte 211
  RefAsNonNull -> byte 212
  Bulk k is -> byte 252 <> byte (8 + fromEnum k) <> foldMap u is
  Managed k is -> byte 251 <> byte (fromEnum k) <> foldMap u is
  RefCast cast nullable h -> byte 251 <> byte (20 + 2 * fromEnum cast + fromEnum nullable) <> putHeap h
  BranchCast onFail l a h b j -> byte 251 <> byte (24 + fromEnum onFail) <> byte (fromEnum a + 2 * fromEnum b) <> u l <> putHeap h <> putHeap j
  AnyConvertExtern -> byte 251 <> byte 26
  ExternConvertAny -> byte 251 <> byte 27
  RefI31 -> byte 251 <> byte 28
  I31Get s -> byte 251 <> byte (if s then 29 else 30)
  where
    putCatch (Catch r t l) = byte (fromEnum r + 2 * fromEnum (isNothing t)) <> foldMap u t <> u l

-- Internal encoder. Public entry point checks the AST before encoding.
encodeCore :: Module -> B.ByteString
encodeCore m =
  L.toStrict . toLazyByteString $
    byteString header
      <> manySec 1 putGroup (groups m)
      <> manySec 2 (\(a, b, e) -> text a <> text b <> putExternal e) (imports m)
      <> manySec 3 u (functions m)
      <> manySec 4 tableEntry (tables m)
      <> manySec 5 putLimits (memories m)
      <> manySec 13 (\i -> byte 0 <> u i) (tags m)
      <> manySec 6 (\(g, e) -> putGlobal g <> putExpr e) (globals m)
      <> manySec 7 (\(k, b, i) -> text k <> byte (fromEnum b) <> u i) (exports m)
      <> foldMap (section 8 . u) (start m)
      <> manySec 9 putElement (elements m)
      <> foldMap (section 12 . u) (dataCount m)
      <> manySec 10 (\(Body ls e) -> size (vector (\(n, t) -> u n <> value t) ls <> putExpr e)) (bodies m)
      <> manySec 11 (\(md, bs) -> putMode 0 md <> size (byteString bs)) (segments m)
      <> foldMap (\(k, bs) -> section 0 (text k <> byteString bs)) (custom m)
  where
    text = size . byteString . T.encodeUtf8
    section i b = byte i <> size b
    manySec _ _ [] = mempty
    manySec i f xs = section i (vector f xs)
    putGroup [s] = putSub s
    putGroup ss = byte 78 <> vector putSub ss
    tableEntry (t, Nothing) = putTable t
    tableEntry (t, Just e) = byte 64 <> byte 0 <> putTable t <> putExpr e
    putMode n Passive = byte (n + 1)
    putMode n Declarative = byte (n + 3)
    putMode n (Active i xs) = byte (n + 2) <> u i <> putExpr xs
    putElement (Element md t xs) = putMode 4 md <> value t <> vector putExpr xs
