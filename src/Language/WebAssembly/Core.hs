{-# LANGUAGE OverloadedStrings #-}
-- | Full core-module transport for compilers using features outside the native
-- AST. Validation, assembly and disassembly use the wasm-tools executable.
-- This module never executes user-supplied code.
module Language.WebAssembly.Core
  ( Profile (..), CoreModule, CoreError (..), coreBytes, coreProfile
  , checkBinary, assemble, assembleBytes, disassemble, verifyNative
  , Section (..), sections, appendCustom
  ) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (unless, when)
import Data.Binary.Get
import Data.Bits ((.&.), shiftL, shiftR)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L
import Data.Text (Text)
import qualified Data.Text.Encoding as UTF8
import Data.Word (Word8)
import Language.WebAssembly.Binary (encode)
import Language.WebAssembly.Validate (ValidatedModule)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.IO (hClose, openBinaryTempFile)
import System.Process (readProcessWithExitCode)

data Profile = Wasm1 | Wasm2 | Wasm3 | Proposals deriving (Eq,Show)
data CoreError = ToolFailure String | Rejected String | BadHeader | BadSection String
  deriving (Eq,Show)

-- Constructor is private. Binary inputs are kept byte-for-byte, including
-- custom sections, non-canonical LEB lengths and all type declarations.
data CoreModule = CoreModule Profile B.ByteString deriving (Eq,Show)

coreBytes :: CoreModule -> B.ByteString
coreBytes (CoreModule _ b) = b

coreProfile :: CoreModule -> Profile
coreProfile (CoreModule p _) = p

features :: Profile -> String
features Wasm1 = "-all,wasm1"
features Wasm2 = "-all,wasm2"
features Wasm3 = "-all,wasm3"
features Proposals = "all"

header :: B.ByteString
header = B.pack [0,97,115,109,1,0,0,0]

temporary :: B.ByteString -> (FilePath -> IO a) -> IO a
temporary bytes use = do
  dir <- getTemporaryDirectory
  bracket (openBinaryTempFile dir "language-wasm") cleanup $ \(path,h) -> do
    B.hPut h bytes
    hClose h
    use path
  where cleanup (path,h) = hClose h >> removeFile path

protect :: IO (Either CoreError a) -> IO (Either CoreError a)
protect action = do
  r <- try action
  pure $ case r of
    Left e -> Left (ToolFailure (show (e :: IOException)))
    Right x -> x

command :: [String] -> IO (Either CoreError ())
command args = do
  (code,_,err) <- readProcessWithExitCode "wasm-tools" args ""
  pure $ case code of
    ExitSuccess -> Right ()
    ExitFailure 1 -> Left (Rejected err)
    _ -> Left (ToolFailure (show code ++ ": " ++ err))

checkBinary :: Profile -> B.ByteString -> IO (Either CoreError CoreModule)
checkBinary p bytes
  | not (header `B.isPrefixOf` bytes) = pure (Left BadHeader)
  | otherwise = protect $ temporary bytes $ \path -> do
      r <- command ["validate","--features=" ++ features p,path]
      pure (CoreModule p bytes <$ r)

verifyNative :: Profile -> ValidatedModule -> IO (Either CoreError CoreModule)
verifyNative p = checkBinary p . encode

convert :: String -> B.ByteString -> IO (Either CoreError B.ByteString)
convert action bytes = protect $ temporary bytes $ \input -> temporary B.empty $ \output -> do
  r <- command [action,input,"-o",output]
  case r of
    Left e -> pure (Left e)
    Right () -> Right <$> B.readFile output

assemble :: Profile -> Text -> IO (Either CoreError CoreModule)
assemble p = assembleBytes p . UTF8.encodeUtf8

assembleBytes :: Profile -> B.ByteString -> IO (Either CoreError CoreModule)
assembleBytes p wat = convert "parse" wat >>= either (pure . Left) (checkBinary p)

disassemble :: CoreModule -> IO (Either CoreError Text)
disassemble m = do
  r <- convert "print" (coreBytes m)
  pure (r >>= either (Left . ToolFailure . show) Right . UTF8.decodeUtf8')

data Section = Section
  { sectionId :: Word8
  , sectionOffset :: Int
  , sectionPayload :: B.ByteString
  } deriving (Eq,Show)

sections :: CoreModule -> Either CoreError [Section]
sections m = case runGetOrFail (skip 8 >> go []) (L.fromStrict (coreBytes m)) of
  Left (_,_,msg) -> Left (BadSection msg)
  Right (_,_,xs) -> Right xs
  where
    go acc = do
      end <- isEmpty
      if end then pure (reverse acc) else do
        pos <- bytesRead
        tag <- getWord8
        size <- len 0
        payload <- getByteString size
        go (Section tag (fromIntegral pos) payload:acc)
    len :: Int -> Get Int
    len shift = do
      x <- getWord8
      when (shift == 28 && x > 15) (fail "section length overflow")
      let part = shiftL (fromIntegral (x .&. 127)) shift
      if x < 128 then pure part else (part +) <$> len (shift+7)

-- | Append compiler metadata without rewriting existing sections.
appendCustom :: Text -> B.ByteString -> CoreModule -> Either CoreError CoreModule
appendCustom n payload (CoreModule p b) = do
  let name = UTF8.encodeUtf8 n
      body = size name <> name <> payload
  unless (toInteger (B.length body) <= 4294967295) (Left (BadSection "custom section too large"))
  pure (CoreModule p (b <> B.singleton 0 <> size body <> body))
  where
    size = B.pack . leb . B.length
    leb x | x < 128 = [fromIntegral x]
          | otherwise = fromIntegral (128 + (x .&. 127)) : leb (shiftR x 7)
