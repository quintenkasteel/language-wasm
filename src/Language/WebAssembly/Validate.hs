module Language.WebAssembly.Validate
  ( ValidatedModule, validate, toModule, ValidationError (..), Problem (..) ) where

import Control.Monad (foldM, forM_, unless, when)
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Text (Text)
import Language.WebAssembly.AST

newtype ValidatedModule = Checked Module deriving (Eq, Show)

toModule :: ValidatedModule -> Module
toModule (Checked m) = m

-- | Zero-based function and instruction positions. Stack top comes first.
data ValidationError
  = DuplicateExport Text
  | UnknownExport Text FuncIdx
  | At FuncIdx Int Problem
  | WrongResult FuncIdx [ValueType] [ValueType]
  deriving (Eq, Show)

data Problem = UnknownLocal LocalIdx | UnknownFunction FuncIdx
             | Underflow | Mismatch ValueType ValueType deriving (Eq, Show)

validate :: Module -> Either ValidationError ValidatedModule
validate m@(Module imports functions exports) = do
  _ <- foldM checkExport Set.empty exports
  forM_ (zip [length imports ..] functions) checkFunction
  pure (Checked m)
  where
    signatures = Seq.fromList ([s | Import _ _ s <- imports] ++ [s | Function s _ _ <- functions])
    checkExport names (Export name idx@(FuncIdx i)) = do
      when (Set.member name names) (Left (DuplicateExport name))
      when (fromIntegral i >= Seq.length signatures) (Left (UnknownExport name idx))
      pure (Set.insert name names)
    checkFunction (index, Function (Signature params result) locals body) = do
      let fid = FuncIdx (fromIntegral index)
          types = Seq.fromList (params ++ locals)
          expected = maybe [] pure result
          step stack (pc, op) = either (Left . At fid pc) Right (effect types signatures stack op)
      actual <- foldM step [] (zip [0..] body)
      unless (actual == expected) (Left (WrongResult fid expected actual))

effect :: Seq.Seq ValueType -> Seq.Seq Signature -> [ValueType] -> Instruction
       -> Either Problem [ValueType]
effect locals functions stack instruction = case instruction of
  I32Const _ -> pure (I32 : stack)
  I64Const _ -> pure (I64 : stack)
  I32Add -> binary I32
  I32Sub -> binary I32
  I32Mul -> binary I32
  I64Add -> binary I64
  I64Sub -> binary I64
  I64Mul -> binary I64
  LocalGet i -> (:stack) <$> local i
  LocalSet i -> local i >>= pop stack
  LocalTee i -> local i >>= pop stack >> pure stack
  Drop -> maybe (Left Underflow) Right (safeTail stack)
  Call i@(FuncIdx n) -> do
    Signature args result <- maybe (Left (UnknownFunction i)) Right (Seq.lookup (fromIntegral n) functions)
    rest <- foldM pop stack (reverse args)
    pure (maybe rest (:rest) result)
  where
    local i@(LocalIdx n) = maybe (Left (UnknownLocal i)) Right (Seq.lookup (fromIntegral n) locals)
    binary t = (t:) <$> foldM pop stack [t,t]
    safeTail [] = Nothing
    safeTail (_:xs) = Just xs
    pop [] _ = Left Underflow
    pop (x:xs) t
      | x == t = Right xs
      | otherwise = Left (Mismatch t x)
