{-# LANGUAGE OverloadedStrings #-}
module Language.WebAssembly.Decode (decode, DecodeError (..), leb, vec, count, name, expect) where

import Control.Monad (forM_, replicateM, unless, when)
import Data.Binary.Get hiding (label)
import Data.Bits (shiftL, testBit, (.&.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L
import Data.Int (Int64)
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text.Encoding as UTF8
import Data.Word (Word8, Word32)
import Language.WebAssembly.AST
import qualified Language.WebAssembly.SIMD as V
import Language.WebAssembly.Numeric (byCode)

data DecodeError = DecodeError Int64 String deriving (Eq, Show)

-- | Decode syntax and resolve type indices. Use validate for stack typing.
-- Custom sections are skipped after checking the name. Never allocate a
-- vector or a run of locals directly from an unchecked count.
decode :: B.ByteString -> Either DecodeError Module
decode bytes
  | B.length bytes > 16777216 = Left (DecodeError 0 "module exceeds 16 MiB")
  | otherwise = case runGetOrFail getModule (L.fromStrict bytes) of
      Left (_,pos,msg) -> Left (DecodeError pos msg)
      Right (_,_,m) -> Right m

leb :: Bool -> Int -> Get Integer
leb signed width = go 0 0
  where
    bound = shiftL 1 (if signed then width-1 else width)
    go n acc = do
      b <- getWord8
      let value = acc + shiftL (fromIntegral (b .&. 127)) n
          end = n+7
          x = if signed && testBit b 6 then value - shiftL 1 end else value
      if testBit b 7
        then if end >= width then fail "LEB128 too long" else go end value
        else if x >= bound || x < negate bound then fail "LEB128 overflow" else pure x

u32 :: Get Word32
u32 = fromInteger <$> leb False 32

count :: Int -> Get Int
count limit = do
  n <- u32
  when (n > fromIntegral limit) (fail "length exceeds limit")
  pure (fromIntegral n)

vec :: Get a -> Get [a]
vec p = count 100000 >>= flip replicateM p

name :: Get Text
name = do
  bytes <- count 16777216 >>= getByteString
  either (const (fail "invalid UTF-8")) pure (UTF8.decodeUtf8' bytes)

expect :: Word8 -> Get ()
expect byte = getWord8 >>= \x -> unless (x == byte) (fail ("expected byte " ++ show byte))

val :: Get ValueType
val = getWord8 >>= \b -> case b of
  0x7f -> pure I32
  0x7e -> pure I64
  0x7d -> pure F32
  0x7c -> pure F64
  0x7b -> pure V128
  0x70 -> pure FuncRef
  0x6f -> pure ExternRef
  0x63 -> Ref Nullable <$> heap
  0x64 -> Ref NonNull <$> heap
  _ -> fail "unsupported value type"

heap :: Get TypeIdx
heap = do
  i <- leb True 33
  when (i < 0) (fail "unsupported abstract heap type")
  pure (TypeIdx (fromInteger i))

field :: Get Field
field = do
  t <- val
  b <- getWord8
  when (b > 1) (fail "invalid mutability")
  pure (Field t (b == 1))

composite :: Get Composite
composite = do
  tag <- lookAhead getWord8
  case tag of
    0x5f -> getWord8 >> Struct <$> vec field
    0x5e -> getWord8 >> Array <$> field
    _ -> FuncType <$> sig

typeEntry :: Get (Either [Composite] Signature)
typeEntry = do
  tag <- lookAhead getWord8
  if tag == 0x4e then getWord8 >> Left <$> vec composite else Right <$> sig

sig :: Get Signature
sig = do
  expect 0x60
  ps <- vec val
  FunctionType ps <$> vec val

sized :: Get a -> Get a
sized p = count 16777216 >>= flip isolate p

-- Consume optional sections in specification order, allowing intervening
-- custom sections. Reject unknown, duplicate or out-of-order sections.
section :: Word8 -> Get a -> Get [a]
section tag p = do
  skipCustom
  done <- isEmpty
  if done then pure [] else do
    b <- lookAhead getWord8
    if b == tag then getWord8 >> sized (vec p) else pure []

skipCustom :: Get ()
skipCustom = do
  done <- isEmpty
  unless done $ do
    b <- lookAhead getWord8
    when (b == 0) $ do
      _ <- getWord8
      sized (name >> getRemainingLazyByteString >> pure ())
      skipCustom

getModule :: Get Module
getModule = do
  magic <- getByteString 8
  unless (magic == B.pack [0,97,115,109,1,0,0,0]) (fail "invalid header")
  entries <- section 1 typeEntry
  let (explicit,rest) = case entries of
        Left xs:ys -> (xs,ys)
        _ -> ([],entries)
      types = Seq.fromList (explicit ++ [FuncType s | Right s <- rest])
  when (any (either (const True) (const False)) rest) (fail "multiple recursive groups")
  -- Check even unreferenced signatures before normalising the type table.
  forM_ (zip [length explicit ..] [s | Right s <- rest]) $ \(i,FunctionType ps r) ->
    forM_ (ps ++ r) $ \t -> case t of
      Ref _ (TypeIdx n) | fromIntegral n > i -> fail "forward type outside recursive group"
      _ -> pure ()
  let resolveType i = case Seq.lookup (fromIntegral i) types of
          Just (FuncType s) -> pure s
          _ -> fail "unknown function type"
      signature = u32 >>= resolveType
  imports <- section 2 (Import <$> name <*> name <*> (expect 0 >> signature))
  signatures <- section 3 signature
  tableLimits <- single =<< section 4 (expect 0x70 >> limits)
  mem <- single =<< section 5 limits
  gs <- section 6 (Global <$> val <*> flag <*> initializer)
  exports <- section 7 getExport
  skipCustom
  end <- isEmpty
  tag <- if end then pure 0 else lookAhead getWord8
  entry <- if tag == 8 then Just <$> (expect 8 >> sized (FuncIdx <$> u32)) else pure Nothing
  entries9 <- section 9 $ do
    tag9 <- lookAhead getWord8
    if tag9 == 3 then expect 3 >> expect 0 >> Left <$> vec (FuncIdx <$> u32)
      else Right <$> ((,) <$> offset <*> vec (FuncIdx <$> u32))
  let declared = concat [fs | Left fs <- entries9]
      elems = [pair | Right pair <- entries9]
  bodies <- section 10 (sized (getBody resolveType))
  bytes <- section 11 ((,) <$> offset <*> (count 16777216 >>= getByteString))
  let res = Resources explicit mem tableLimits gs entry declared elems bytes
  skipCustom
  done <- isEmpty
  unless done (fail "unexpected section")
  unless (length signatures == length bodies) (fail "function/code count mismatch")
  when (sum [toInteger n | (groups,_) <- bodies, (n,_) <- groups] > 1000000)
    (fail "too many expanded locals")
  let build s (groups,ops) = Function s (concatMap (uncurry replicate) groups) ops
  pure (ModuleWith res imports (zipWith build signatures bodies) exports)

  where
    single [] = pure Nothing
    single [x] = pure (Just x)
    single _ = fail "multiple tables or memories"
    flag = getWord8 >>= \x -> case x of
      0 -> pure False
      1 -> pure True
      _ -> fail "invalid flag"
    limits = do
      hasMax <- flag
      lo <- u32
      Limits lo <$> if hasMax then Just <$> u32 else pure Nothing
    offset = expect 0 >> expect 65 >> (fromInteger <$> leb True 32) <* expect 11
    initializer = (getWord8 >>= \b -> case b of
      35 -> GlobalGet . GlobalIdx <$> u32
      65 -> I32Const . fromInteger <$> leb True 32
      66 -> I64Const . fromInteger <$> leb True 64
      67 -> F32Const <$> getWord32le
      68 -> F64Const <$> getWord64le
      _ -> fail "unsupported initializer") <* expect 11
    getExport = do
      n <- name
      b <- getWord8
      i <- u32
      case b of
        0 -> pure (Export n (FuncIdx i))
        1 | i == 0 -> pure (ExportTable n)
        2 | i == 0 -> pure (ExportMemory n)
        3 -> pure (ExportGlobal n (GlobalIdx i))
        _ -> fail "unsupported export"

getBody :: (Word32 -> Get Signature) -> Get ([(Int,ValueType)], [Instruction])
getBody resolveType = do
  groups <- vec ((,) <$> count 1000000 <*> val)
  ops <- instructions resolveType 0
  expect 11
  pure (groups,ops)

instructions :: (Word32 -> Get Signature) -> Int -> Get [Instruction]
instructions resolveType depth
  | depth > 256 = fail "control nesting limit"
  | otherwise = go 0 []
  where
    go :: Int -> [Instruction] -> Get [Instruction]
    go n acc = do
      b <- lookAhead getWord8
      if b == 11 || b == 5 then pure (reverse acc) else do
        when (n >= 1000000) (fail "instruction limit")
        _ <- getWord8
        op <- instruction b
        go (n+1) (op:acc)
    blockType = do
      b <- lookAhead getWord8
      case b of
        0x40 -> getWord8 >> pure (Signature [] Nothing)
        _ | b >= 0x41 && b <= 0x7f -> Signature [] . Just <$> val
        _ -> do
          i <- leb True 33
          when (i < 0) (fail "negative block type")
          resolveType (fromInteger i)
    nested = instructions resolveType (depth+1)
    label = LabelIdx <$> u32
    instruction b = case b of
      0 -> pure Unreachable
      1 -> pure Nop
      2 -> BlockSig <$> blockType <*> nested <* expect 11
      3 -> LoopSig <$> blockType <*> nested <* expect 11
      4 -> do
        t <- blockType
        yes <- nested
        tag <- getWord8
        no <- if tag == 5 then nested <* expect 11 else pure []
        pure (IfSig t yes no)
      12 -> Br <$> label
      13 -> BrIf <$> label
      14 -> BrTable <$> vec label <*> label
      15 -> pure Return
      16 -> Call . FuncIdx <$> u32
      17 -> CallIndirect <$> (u32 >>= resolveType) <* expect 0
      18 -> ReturnCall . FuncIdx <$> u32
      20 -> CallRef . TypeIdx <$> u32
      21 -> ReturnCallRef . TypeIdx <$> u32
      208 -> RefNull <$> heap
      209 -> pure RefIsNull
      210 -> RefFunc . FuncIdx <$> u32
      212 -> pure RefAsNonNull
      253 -> do
        code <- u32
        (mn,info) <- maybe (fail "unknown SIMD operation") pure (M.lookup code V.byOpcode)
        arg <- traverse (const (MemArg <$> u32 <*> u32)) (V.alignment info)
        Simd mn arg <$> replicateM (V.immediateCount info) getWord8
      251 -> do
        sub <- u32
        let tid = TypeIdx <$> u32
        case sub of
          0 -> StructNew <$> tid
          1 -> StructNewDefault <$> tid
          2 -> StructGet <$> tid <*> u32
          5 -> StructSet <$> tid <*> u32
          6 -> ArrayNew <$> tid
          7 -> ArrayNewDefault <$> tid
          8 -> ArrayNewFixed <$> tid <*> u32
          17 -> ArrayCopy <$> tid <*> tid
          11 -> ArrayGet <$> tid
          14 -> ArraySet <$> tid
          15 -> pure ArrayLen
          _ -> fail "unknown GC opcode"
      26 -> pure Drop
      27 -> pure Select
      32 -> LocalGet . LocalIdx <$> u32
      33 -> LocalSet . LocalIdx <$> u32
      34 -> LocalTee . LocalIdx <$> u32
      35 -> GlobalGet . GlobalIdx <$> u32
      36 -> GlobalSet . GlobalIdx <$> u32
      _ | b >= 40 && b <= 62 -> Access (toEnum (fromIntegral b - 40)) <$> (MemArg <$> u32 <*> u32)
      63 -> expect 0 >> pure MemorySize
      64 -> expect 0 >> pure MemoryGrow
      252 -> u32 >>= \sub -> case sub of
        10 -> expect 0 >> expect 0 >> pure MemoryCopy
        11 -> expect 0 >> pure MemoryFill
        _ -> fail "unsupported bulk instruction"
      65 -> I32Const . fromInteger <$> leb True 32
      66 -> I64Const . fromInteger <$> leb True 64
      67 -> F32Const <$> getWord32le
      68 -> F64Const <$> getWord64le
      _ -> maybe (fail ("unknown opcode " ++ show b)) pure (M.lookup b byCode)
