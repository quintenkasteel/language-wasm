{-# LANGUAGE OverloadedStrings #-}

-- | Generate an ABI manifest from a checked module. Every public function
-- and imported function is checked at the JavaScript boundary. Internal
-- functions may use arbitrary Wasm types.
module Language.WebAssembly.JavaScript (manifest, coreManifest, FFIError (..)) where

import Data.Char (ord)
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import Language.WebAssembly.AST
import qualified Language.WebAssembly.Core as Core
import qualified Language.WebAssembly.Core.AST as W
import Language.WebAssembly.Validate (ValidatedModule, toModule)
import Numeric (showHex)

data FFIError
  = UnsupportedBoundaryType Text ValueType
  | UnsupportedCoreType Text W.Type
  | AmbiguousImport Text Text
  | UnknownFunctionIndex FuncIdx
  deriving (Eq, Show)

-- Encode JSON strings as data. Quotes, control characters, line separators
-- and names such as "__proto__" cannot alter generated JavaScript.
quoted :: Text -> Text
quoted t = "\"" <> T.concatMap escape t <> "\""
  where
    escape c
      | ord c < 32 || c `elem` ("\"\\<>&\x2028\x2029" :: String) =
          "\\u" <> T.justifyRight 4 '0' (T.pack (showHex (ord c) ""))
      | otherwise = T.singleton c

array :: [Text] -> Text
array xs = "[" <> T.intercalate "," xs <> "]"

manifest :: ValidatedModule -> Either FFIError Text
manifest checked = do
  visible <- traverse exported [(n, i) | Export n i <- exports]
  describe imports visible []
  where
    ModuleWith _ imports fs exports = toModule checked
    funcs = Seq.fromList ([s | Import _ _ s <- imports] ++ [s | Function s _ _ <- fs])
    exported (n, i@(FuncIdx k)) = case Seq.lookup (fromIntegral k) funcs of
      Nothing -> Left (UnknownFunctionIndex i)
      Just s -> Right (n, s)

-- | Only JS-visible signatures need conversion. Managed internal functions
-- may refer to any recursion group. The engine checks imported resources.
coreManifest :: Core.CoreModule -> Either FFIError Text
coreManifest checked = do
  hostImports <- traverse host [(a, b, i) | (a, b, W.FunctionType i) <- W.imports m]
  visible <- traverse exported [(n, i) | (n, W.Functions, i) <- W.exports m]
  let resources = [(a, b) | (a, b, k) <- W.imports m, resource k]
  mapM_ (unique hostImports) resources
  describe hostImports visible resources
  where
    m = Core.toAST checked
    defs = Seq.fromList (concat (W.groups m))
    funcs = Seq.fromList ([i | (_, _, W.FunctionType i) <- W.imports m] ++ W.functions m)
    resource (W.FunctionType _) = False
    resource _ = True
    unique hosts (a, b)
      | any (\(Import x y _) -> (x, y) == (a, b)) hosts = Left (AmbiguousImport a b)
      | otherwise = Right ()
    host (a, b, i) = Import a b <$> sig (a <> "." <> b) i
    exported (n, i) = case Seq.lookup i funcs of
      Just j -> (,) n <$> sig n j
      Nothing -> Left (UnknownFunctionIndex (FuncIdx (fromIntegral i)))
    sig n i = case Seq.lookup i defs of
      Just (W.Sub _ _ (W.Function ps rs)) -> FunctionType <$> traverse (value n) ps <*> traverse (value n) rs
      _ -> Left (UnknownFunctionIndex (FuncIdx (fromIntegral i)))
    value key t = case t of
      W.I32 -> Right I32
      W.I64 -> Right I64
      W.F32 -> Right F32
      W.F64 -> Right F64
      W.Ref True W.Extern -> Right ExternRef
      _ -> Left (UnsupportedCoreType key t)

describe :: [Import] -> [(Text, Signature)] -> [(Text, Text)] -> Either FFIError Text
describe imports exports resources = do
  bindings <- traverse host (M.toAscList grouped)
  visible <- traverse exported exports
  let extra = if null resources then "" else ",\"resources\":" <> array [array [quoted a, quoted b] | (a, b) <- resources]
  pure ("{\"imports\":" <> array bindings <> ",\"exports\":" <> array visible <> extra <> "}")
  where
    grouped = M.fromListWith (++) [((m, n), [sig]) | Import m n sig <- imports]
    host ((m, n), s : ss)
      | all (== s) ss = entry [m, n] (m <> "." <> n) s
    host ((m, n), _) = Left (AmbiguousImport m n)
    exported (n, s) = entry [n] n s
    entry names key (FunctionType ps r) = do
      args <- traverse (value key) ps
      result <- traverse (value key) r
      pure (array (map quoted names ++ [array args, array result]))
    value key t = case t of
      I32 -> pure "\"i32\""
      I64 -> pure "\"i64\""
      F32 -> pure "\"f32\""
      F64 -> pure "\"f64\""
      ExternRef -> pure "\"externref\""
      _ -> Left (UnsupportedBoundaryType key t)
