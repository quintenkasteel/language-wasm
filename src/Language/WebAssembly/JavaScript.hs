{-# LANGUAGE OverloadedStrings #-}
-- | Generate an ABI manifest from a checked module. Every public function
-- and imported function is checked at the JavaScript boundary. Internal
-- functions may use arbitrary Wasm types.
module Language.WebAssembly.JavaScript (manifest, FFIError (..)) where

import Data.Char (ord)
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import Language.WebAssembly.AST
import Language.WebAssembly.Validate (ValidatedModule, toModule)
import Numeric (showHex)

data FFIError
  = UnsupportedBoundaryType Text ValueType
  | AmbiguousImport Text Text
  | UnknownFunctionIndex FuncIdx
  deriving (Eq,Show)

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
  bindings <- traverse host (M.toAscList grouped)
  visible <- traverse exported [(n,i) | Export n i <- exports]
  pure ("{\"imports\":" <> array bindings <> ",\"exports\":" <> array visible <> "}")
  where
    ModuleWith _ imports fs exports = toModule checked
    grouped = M.fromListWith (++) [((m,n),[sig]) | Import m n sig <- imports]
    funcs = Seq.fromList ([s | Import _ _ s <- imports] ++ [s | Function s _ _ <- fs])
    host ((m,n),s:ss)
      | all (==s) ss = entry [m,n] (m <> "." <> n) s
    host ((m,n),_) = Left (AmbiguousImport m n)
    exported (n,i@(FuncIdx k)) = case Seq.lookup (fromIntegral k) funcs of
      Nothing -> Left (UnknownFunctionIndex i)
      Just s -> entry [n] n s
    entry names key (Signature ps r) = do
      args <- traverse (value key) ps
      result <- traverse (value key) (maybe [] pure r)
      pure (array (map quoted names ++ [array args,array result]))
    value key t = case t of
      I32 -> pure "\"i32\""
      I64 -> pure "\"i64\""
      F32 -> pure "\"f32\""
      F64 -> pure "\"f64\""
      ExternRef -> pure "\"externref\""
      _ -> Left (UnsupportedBoundaryType key t)
