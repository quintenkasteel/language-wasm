module Language.WebAssembly.Binary (encode, decode, DecodeError (..)) where

import Data.Bits (shiftR, (.&.), (.|.))
import qualified Data.ByteString as B
import Data.ByteString.Builder (Builder, byteString, lazyByteString, toLazyByteString, word32LE, word64LE, word8)
import qualified Data.ByteString.Lazy as L
import Data.Maybe (maybeToList)
import Data.List (group, mapAccumL)
import qualified Data.Map.Strict as Map
import qualified Data.Text.Encoding as Text
import Data.Word (Word8)
import Language.WebAssembly.AST
import Language.WebAssembly.Decode (decode, DecodeError (..))
import Language.WebAssembly.Numeric (numeric)
import Language.WebAssembly.Validate (ValidatedModule, toModule)

-- | Canonical signed and unsigned LEB128. Arithmetic right shift preserves sign.
leb :: Bool -> Integer -> Builder
leb signed n
  | done = word8 low
  | otherwise = word8 (low .|. 128) <> leb signed (shiftR n 7)
  where
    low = fromIntegral (n .&. 127)
    done = if signed then n >= -64 && n < 64 else n < 128

unsigned :: Integral a => a -> Builder
unsigned = leb False . toInteger

vector :: (a -> Builder) -> [a] -> Builder
vector put xs = unsigned (length xs) <> foldMap put xs

sized :: Builder -> Builder
sized b = unsigned (L.length bytes) <> lazyByteString bytes
  where bytes = toLazyByteString b

section :: Word8 -> (a -> Builder) -> [a] -> Builder
section _ _ [] = mempty
section tag put xs = word8 tag <> sized (vector put xs)

value :: ValueType -> Builder
value I32 = word8 0x7f
value I64 = word8 0x7e
value F32 = word8 0x7d
value F64 = word8 0x7c

signature :: Signature -> Builder
signature (Signature ps r) = word8 0x60 <> vector value ps <> vector value (maybe [] pure r)

-- | Encode a validated module, sharing signatures in first-use order.
encode :: ValidatedModule -> B.ByteString
encode checked = L.toStrict . toLazyByteString $ mconcat
  [ byteString (B.pack [0,97,115,109,1,0,0,0])
  , section 1 signature unique
  , section 2 putImport (zip imports indices)
  , section 3 unsigned (take (length functions) (drop (length imports) indices))
  , section 4 ((word8 0x70 <>) . limits) (maybeToList (table res))
  , section 5 limits (maybeToList (memory res))
  , section 6 putGlobal (globals res)
  , section 7 putExport exports
  , maybe mempty (\i -> word8 8 <> sized (func i)) (start res)
  , section 9 (\(n,fs) -> offset n <> vector func fs) (elements res)
  , section 10 putFunction functions
  , section 11 (\(n,bs) -> offset n <> sized (byteString bs)) (segments res)
  ]
  where
    ModuleWith res imports functions exports = toModule checked
    sigs = [s | Import _ _ s <- imports] ++ [s | Function s _ _ <- functions]
      ++ concat [concatMap indirect ops | Function _ _ ops <- functions]
    indirect op = case op of
      CallIndirect s -> [s]
      Block _ xs -> concatMap indirect xs
      Loop _ xs -> concatMap indirect xs
      If _ xs ys -> concatMap indirect (xs ++ ys)
      _ -> []
    limits (Limits lo hi) = word8 (maybe 0 (const 1) hi) <> unsigned lo <> foldMap unsigned hi
    func (FuncIdx i) = unsigned i
    emit = instruction typeIds
    offset n = word8 0 <> emit (I32Const n) <> word8 11
    putGlobal (Global t mut x) = value t <> word8 (if mut then 1 else 0) <> emit x <> word8 11
    (typeIds, indices) = mapAccumL intern Map.empty sigs
    unique = Map.elems (Map.fromList [(i,s) | (s,i) <- Map.toList typeIds])
    intern acc s = case Map.lookup s acc of
      Just i -> (acc,i)
      Nothing -> let i = Map.size acc in (Map.insert s i acc,i)
    name = sized . byteString . Text.encodeUtf8
    putImport (Import m n _, i) = name m <> name n <> word8 0 <> unsigned i
    putExport (Export n (FuncIdx i)) = name n <> word8 0 <> unsigned i
    putExport (ExportGlobal n (GlobalIdx i)) = name n <> word8 3 <> unsigned i
    putExport (ExportMemory n) = name n <> word8 2 <> word8 0
    putExport (ExportTable n) = name n <> word8 1 <> word8 0
    putFunction (Function _ locals ops) =
      sized (vector putGroup (group locals) <> foldMap emit ops <> word8 11)
    putGroup xs = unsigned (length xs) <> foldMap value (take 1 xs)

instruction :: Map.Map Signature Int -> Instruction -> Builder
instruction ids op = case op of
  GlobalGet (GlobalIdx i) -> word8 35 <> unsigned i
  GlobalSet (GlobalIdx i) -> word8 36 <> unsigned i
  Access a (MemArg align off) -> word8 (40 + fromIntegral (fromEnum a)) <> unsigned align <> unsigned off
  MemorySize -> word8 63 <> word8 0
  MemoryGrow -> word8 64 <> word8 0
  MemoryCopy -> word8 252 <> word8 10 <> word8 0 <> word8 0
  MemoryFill -> word8 252 <> word8 11 <> word8 0
  CallIndirect s -> word8 17 <> unsigned (ids Map.! s) <> word8 0
  Call (FuncIdx i) -> word8 0x10 <> unsigned i
  Drop -> word8 0x1a
  LocalGet (LocalIdx i) -> word8 0x20 <> unsigned i
  LocalSet (LocalIdx i) -> word8 0x21 <> unsigned i
  LocalTee (LocalIdx i) -> word8 0x22 <> unsigned i
  I32Const x -> word8 0x41 <> leb True (toInteger x)
  I64Const x -> word8 0x42 <> leb True (toInteger x)
  F32Const x -> word8 0x43 <> word32LE x
  F64Const x -> word8 0x44 <> word64LE x
  Unreachable -> word8 0
  Nop -> word8 1
  Block t xs -> word8 2 <> blockType t <> body xs
  Loop t xs -> word8 3 <> blockType t <> body xs
  If t xs [] -> word8 4 <> blockType t <> body xs
  If t xs ys -> word8 4 <> blockType t <> foldMap emit xs <> word8 5 <> body ys
  Br l -> word8 12 <> label l
  BrIf l -> word8 13 <> label l
  BrTable ls l -> word8 14 <> vector label ls <> label l
  Return -> word8 15
  ReturnCall (FuncIdx i) -> word8 18 <> unsigned i
  Select -> word8 27
  _ -> case numeric op of
    Just (code,_,_,_) -> word8 code
    Nothing -> error "unvalidated instruction"
  where
    emit = instruction ids
    blockType = maybe (word8 0x40) value
    body xs = foldMap emit xs <> word8 11
    label (LabelIdx i) = unsigned i
