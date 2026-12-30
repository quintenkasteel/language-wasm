{-# LANGUAGE OverloadedStrings #-}

-- | Native Core 3.0 binary API. Construct a module using Core.AST and
-- validate it with fromAST. No external process participates in codegen.
module Language.WebAssembly.Core
  ( Profile (..),
    CoreModule,
    CoreError (..),
    coreBytes,
    coreProfile,
    fromAST,
    toAST,
    fromBinary,
    fromWat,
    toWat,
    checkBinary,
    assemble,
    assembleBytes,
    disassemble,
    verifyNative,
    Section (..),
    sections,
    appendCustom,
  )
where

import Control.Monad (when)
import Data.Binary.Get
import Data.Bits (shiftL, (.&.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L
import Data.Text (Text)
import qualified Data.Text.Encoding as UTF8
import Data.Word (Word8)
import Language.WebAssembly.Binary (encode)
import qualified Language.WebAssembly.Core.AST as C
import Language.WebAssembly.Core.Codec (decodeCore, encodeCore)
import Language.WebAssembly.Core.Validate (validateCore)
import Language.WebAssembly.Core.Wat (parseCore, printCore)
import Language.WebAssembly.Parser (parseWatBytes)
import Language.WebAssembly.Validate (ValidatedModule, validate)

data Profile = Wasm1 | Wasm2 | Wasm3 | Proposals deriving (Eq, Show)

data CoreError = Rejected String | BadHeader | BadSection String deriving (Eq, Show)

data CoreModule = CoreModule Profile C.Module deriving (Eq, Show)

coreBytes :: CoreModule -> B.ByteString
coreBytes = encodeCore . toAST

toAST :: CoreModule -> C.Module
toAST (CoreModule _ m) = m

coreProfile :: CoreModule -> Profile
coreProfile (CoreModule p _) = p

fromAST :: C.Module -> Either CoreError CoreModule
fromAST m = either (Left . Rejected) (const (Right (CoreModule Wasm3 m))) (validateCore m)

fromBinary :: B.ByteString -> Either CoreError CoreModule
fromBinary bs = either (Left . BadSection) fromAST (decodeCore bs)

-- Legacy IO wrappers. Only the pinned Core 3 profile is implemented.
checkBinary :: Profile -> B.ByteString -> IO (Either CoreError CoreModule)
checkBinary Wasm3 = pure . fromBinary
checkBinary _ = const (pure (Left (Rejected "only Core 3.0 is supported")))

verifyNative :: Profile -> ValidatedModule -> IO (Either CoreError CoreModule)
verifyNative p = checkBinary p . encode

assemble :: Profile -> Text -> IO (Either CoreError CoreModule)
assemble p = assembleBytes p . UTF8.encodeUtf8

checked :: (Show e) => Either e a -> Either CoreError a
checked = either (Left . Rejected . show) Right

-- | Parse canonical indexed WAT or the compact compiler syntax.
fromWat :: Text -> Either CoreError CoreModule
fromWat text = case parseCore text of
  Right ast -> fromAST ast
  Left _ -> do
    ast <- checked (parseWatBytes (UTF8.encodeUtf8 text))
    v <- checked (validate ast)
    fromBinary (encode v)

toWat :: CoreModule -> Either CoreError Text
toWat = either (Left . Rejected) Right . printCore . toAST

assembleBytes :: Profile -> B.ByteString -> IO (Either CoreError CoreModule)
assembleBytes Wasm3 wat = pure (checked (UTF8.decodeUtf8' wat) >>= fromWat)
assembleBytes _ _ = pure (Left (Rejected "only Core 3.0 is supported"))

disassemble :: CoreModule -> IO (Either CoreError Text)
disassemble = pure . toWat

data Section = Section
  { sectionId :: Word8,
    sectionOffset :: Int,
    sectionPayload :: B.ByteString
  }
  deriving (Eq, Show)

sections :: CoreModule -> Either CoreError [Section]
sections m = case runGetOrFail (skip 8 >> go []) (L.fromStrict (coreBytes m)) of
  Left (_, _, msg) -> Left (BadSection msg)
  Right (_, _, xs) -> Right xs
  where
    go acc = do
      end <- isEmpty
      if end
        then pure (reverse acc)
        else do
          pos <- bytesRead
          tag <- getWord8
          size <- len 0
          payload <- getByteString size
          go (Section tag (fromIntegral pos) payload : acc)
    len :: Int -> Get Int
    len shift = do
      x <- getWord8
      when (shift == 28 && x > 15) (fail "section length overflow")
      let part = shiftL (fromIntegral (x .&. 127)) shift
      if x < 128 then pure part else (part +) <$> len (shift + 7)

appendCustom :: Text -> B.ByteString -> CoreModule -> Either CoreError CoreModule
appendCustom n payload (CoreModule p m) = do
  when
    (toInteger (B.length payload) + toInteger (B.length (UTF8.encodeUtf8 n)) + 5 > 4294967295)
    (Left (BadSection "custom section too large"))
  pure (CoreModule p m {C.custom = C.custom m ++ [(n, payload)]})
