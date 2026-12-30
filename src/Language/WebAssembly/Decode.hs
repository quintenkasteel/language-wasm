{-# LANGUAGE OverloadedStrings #-}
module Language.WebAssembly.Decode (decode, DecodeError (..)) where

import Control.Monad (replicateM, unless, when)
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
  _ -> fail "unsupported value type"

sig :: Get Signature
sig = do
  expect 0x60
  ps <- vec val
  n <- count 1
  Signature ps <$> if n == 0 then pure Nothing else Just <$> val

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
  types <- Seq.fromList <$> section 1 sig
  let signature = do
        i <- u32
        maybe (fail "unknown type") pure (Seq.lookup (fromIntegral i) types)
  imports <- section 2 (Import <$> name <*> name <*> (expect 0 >> signature))
  signatures <- section 3 signature
  exports <- section 7 (Export <$> name <*> (expect 0 >> (FuncIdx <$> u32)))
  bodies <- section 10 (sized getBody)
  skipCustom
  done <- isEmpty
  unless done (fail "unexpected section")
  unless (length signatures == length bodies) (fail "function/code count mismatch")
  when (sum [toInteger n | (groups,_) <- bodies, (n,_) <- groups] > 1000000)
    (fail "too many expanded locals")
  let build s (groups,ops) = Function s (concatMap (uncurry replicate) groups) ops
  pure (Module imports (zipWith build signatures bodies) exports)

getBody :: Get ([(Int,ValueType)], [Instruction])
getBody = do
  groups <- vec ((,) <$> count 1000000 <*> val)
  ops <- instructions 0
  expect 11
  pure (groups,ops)

instructions :: Int -> Get [Instruction]
instructions depth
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
      if b == 0x40 then getWord8 >> pure Nothing else Just <$> val
    nested = instructions (depth+1)
    label = LabelIdx <$> u32
    instruction b = case b of
      0 -> pure Unreachable
      1 -> pure Nop
      2 -> Block <$> blockType <*> nested <* expect 11
      3 -> Loop <$> blockType <*> nested <* expect 11
      4 -> do
        t <- blockType
        yes <- nested
        tag <- getWord8
        no <- if tag == 5 then nested <* expect 11 else pure []
        pure (If t yes no)
      12 -> Br <$> label
      13 -> BrIf <$> label
      14 -> BrTable <$> vec label <*> label
      15 -> pure Return
      16 -> Call . FuncIdx <$> u32
      18 -> ReturnCall . FuncIdx <$> u32
      26 -> pure Drop
      27 -> pure Select
      32 -> LocalGet . LocalIdx <$> u32
      33 -> LocalSet . LocalIdx <$> u32
      34 -> LocalTee . LocalIdx <$> u32
      65 -> I32Const . fromInteger <$> leb True 32
      66 -> I64Const . fromInteger <$> leb True 64
      67 -> F32Const <$> getWord32le
      68 -> F64Const <$> getWord64le
      _ -> maybe (fail ("unknown opcode " ++ show b)) pure (M.lookup b byCode)
