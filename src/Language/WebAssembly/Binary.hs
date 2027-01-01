module Language.WebAssembly.Binary (encode, encodeNamed, decode, DecodeError (..)) where

import Data.Bits (shiftR, (.&.), (.|.))
import qualified Data.ByteString as B
import Data.ByteString.Builder (Builder, byteString, lazyByteString, toLazyByteString, word32LE, word64LE, word8)
import qualified Data.ByteString.Lazy as L
import Data.Maybe (maybeToList)
import Data.List (group, mapAccumL)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text.Encoding as Text
import Data.Word (Word8)
import Language.WebAssembly.AST
import qualified Language.WebAssembly.SIMD as V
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
value V128 = word8 0x7b
value I32 = word8 0x7f
value I64 = word8 0x7e
value F32 = word8 0x7d
value F64 = word8 0x7c
value FuncRef = word8 0x70
value ExternRef = word8 0x6f
value (Ref n (TypeIdx i)) = word8 (if n == Nullable then 0x63 else 0x64) <> leb True (toInteger i)

composite :: Composite -> Builder
composite (Struct fields) = word8 0x5f <> vector field fields
composite (Array f) = word8 0x5e <> field f
composite (FuncType s) = signature s

field :: Field -> Builder
field (Field t mutable) = value t <> word8 (if mutable then 1 else 0)

signature :: Signature -> Builder
signature (FunctionType ps rs) = word8 0x60 <> vector value ps <> vector value rs

-- | Encode a validated module, sharing signatures in first-use order.
encode :: ValidatedModule -> B.ByteString
encode checked = L.toStrict . toLazyByteString $ mconcat
  [ byteString (B.pack [0,97,115,109,1,0,0,0])
  , section 1 id (groupTypes ++ map signature unique)
  , section 2 putImport (zip imports indices)
  , section 3 unsigned (take (length functions) (drop (length imports) indices))
  , section 4 ((word8 0x70 <>) . limits) (maybeToList (table res))
  , section 5 limits (maybeToList (memory res))
  , section 6 putGlobal (globals res)
  , section 7 putExport exports
  , maybe mempty (\i -> word8 8 <> sized (func i)) (start res)
  , section 9 id (declarations ++ [offset n <> vector func fs | (n,fs) <- elements res])
  , section 10 putFunction functions
  , section 11 (\(n,bs) -> offset n <> sized (byteString bs)) (segments res)
  ]
  where
    ModuleWith res imports functions exports = toModule checked
    sigs = [s | Import _ _ s <- imports] ++ [s | Function s _ _ <- functions]
      ++ concat [concatMap indirect ops | Function _ _ ops <- functions]
    indirect op = case op of
      CallIndirect s -> [s]
      BlockSig t xs -> indexed t ++ concatMap indirect xs
      LoopSig t xs -> indexed t ++ concatMap indirect xs
      IfSig t xs ys -> indexed t ++ concatMap indirect (xs ++ ys)
      _ -> []
    indexed (Signature [] _) = []
    indexed t = [t]
    limits (Limits lo hi) = word8 (maybe 0 (const 1) hi) <> unsigned lo <> foldMap unsigned hi
    declarations = [word8 3 <> word8 0 <> vector func fs | let fs = declaredFunctions res, not (null fs)]
    func (FuncIdx i) = unsigned i
    emit = instruction typeIds
    offset n = word8 0 <> emit (I32Const n) <> word8 11
    putGlobal (Global t mut x) = value t <> word8 (if mut then 1 else 0) <> emit x <> word8 11
    explicit = recTypes res
    groupTypes = [word8 0x4e <> vector composite explicit | not (null explicit)]
    declared = Map.fromList [(s,i) | (i,FuncType s) <- zip [0..] explicit]
    (typeIds, indices) = mapAccumL intern declared sigs
    unique = Map.elems (Map.fromList [(i,s) | (s,i) <- Map.toList typeIds, i >= length explicit])
    intern acc s = case Map.lookup s acc of
      Just i -> (acc,i)
      Nothing -> let i = length explicit + Map.size acc - Map.size declared in (Map.insert s i acc,i)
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
  Simd name arg bytes -> word8 253 <> unsigned (V.opcode (V.byMnemonic Map.! name))
    <> foldMap (\(MemArg align off) -> unsigned align <> unsigned off) arg <> foldMap word8 bytes
  RefNull (TypeIdx i) -> word8 0xd0 <> leb True (toInteger i)
  RefIsNull -> word8 0xd1
  RefFunc (FuncIdx i) -> word8 0xd2 <> unsigned i
  RefAsNonNull -> word8 0xd4
  CallRef (TypeIdx i) -> word8 20 <> unsigned i
  ReturnCallRef (TypeIdx i) -> word8 21 <> unsigned i
  StructNew i -> gc 0 i
  StructNewDefault i -> gc 1 i
  StructGet i j -> gc 2 i <> unsigned j
  StructSet i j -> gc 5 i <> unsigned j
  ArrayNew i -> gc 6 i
  ArrayNewDefault i -> gc 7 i
  ArrayNewFixed i n -> gc 8 i <> unsigned n
  ArrayCopy dst (TypeIdx src) -> gc 17 dst <> unsigned src
  ArrayGet i -> gc 11 i
  ArraySet i -> gc 14 i
  ArrayLen -> word8 251 <> word8 15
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
  BlockSig t xs -> word8 2 <> blockType t <> body xs
  LoopSig t xs -> word8 3 <> blockType t <> body xs
  IfSig t xs [] -> word8 4 <> blockType t <> body xs
  IfSig t xs ys -> word8 4 <> blockType t <> foldMap emit xs <> word8 5 <> body ys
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
    gc code (TypeIdx i) = word8 251 <> word8 code <> unsigned i
    emit = instruction ids
    blockType (Signature [] t) = maybe (word8 0x40) value t
    blockType t = leb True (toInteger (ids Map.! t))
    body xs = foldMap emit xs <> word8 11
    label (LabelIdx i) = unsigned i

-- | Attach a standard name section in function index order, including imports.
encodeNamed :: [Text] -> ValidatedModule -> B.ByteString
encodeNamed names m = encode m <> L.toStrict (toLazyByteString custom)
  where
    ModuleWith _ imports fs _ = toModule m
    entries = zip [0::Int ..] (take (length imports + length fs) names)
    put (i,n) = unsigned i <> sized (byteString (Text.encodeUtf8 n))
    custom = word8 0 <> sized (byteString (B.pack [4,110,97,109,101]) <> section 1 put entries)
