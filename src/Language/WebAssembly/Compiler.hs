{-# LANGUAGE OverloadedStrings #-}
-- | Two-pass linker for compiler backends. Symbols are module-local. Imports
-- precede definitions even when a caller references a later definition.
module Language.WebAssembly.Compiler
  ( Program (..), Procedure (..), Statement (..), SourceSpan (..), LinkError (..)
  , Artifact (..), iterateI32, foldStepsI32, scanI32, compile, compileOptimized, compileFast, compileRelease, compileWith
  ) where

import Control.Monad (foldM)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import Data.Word (Word32)
import Language.WebAssembly.AST
import Language.WebAssembly.Binary (encode, encodeNamed)
import Language.WebAssembly.Reachability (compact)
import Language.WebAssembly.Optimize (Pass (..), optimizeWith)
import Language.WebAssembly.Pretty (renderWat)
import Language.WebAssembly.Scan (scanPrefix)
import Language.WebAssembly.Validate

data SourceSpan = SourceSpan FilePath Int Int Int Int deriving (Eq,Show)

data Program = Program
  { resources :: Resources
  , hostFunctions :: [(Text,Import)]
  , procedures :: [Procedure]
  , publicFunctions :: [(Text,Text)] -- ^ (external name, internal symbol)
  , resourceExports :: [Export]
  } deriving (Eq,Show)

data Procedure = Procedure
  { symbol :: Text
  , parameters :: [(Text,ValueType)]
  , returns :: Maybe ValueType
  , variables :: [(Text,ValueType)]
  , statements :: [Statement]
  } deriving (Eq,Show)

data Statement
  = Emit Instruction
  | Get Text | Set Text | Tee Text
  | Invoke Text | TailInvoke Text | FunctionRef Text
  | Scope Text (Maybe ValueType) [Statement]
  | Repeat Text (Maybe ValueType) [Statement]
  | Choose (Maybe ValueType) [Statement] [Statement]
  | Jump Text | JumpIf Text
  | Located SourceSpan Statement
  deriving (Eq,Show)

data LinkError
  = DuplicateSymbol Text
  | UnknownSymbol Text
  | InProcedure Text (Maybe SourceSpan) LinkError
  | ValidationFailed ValidationError
  deriving (Eq,Show)

data Artifact = Artifact
  { validated :: ValidatedModule
  , wasm :: B.ByteString
  , wat :: Text
  , functionIndices :: M.Map Text FuncIdx
  } deriving (Eq,Show)

type Symbols = M.Map Text Word32

allocate :: [Text] -> Either LinkError Symbols
allocate = foldM add M.empty . zip [0..]
  where
    add acc (i,n)
      | M.member n acc = Left (DuplicateSymbol n)
      | otherwise = Right (M.insert n i acc)

lookupSymbol :: Symbols -> Text -> Either LinkError Word32
lookupSymbol env n = maybe (Left (UnknownSymbol n)) Right (M.lookup n env)

compile :: Program -> Either LinkError Artifact
compile = compileWith []

compileOptimized :: Program -> Either LinkError Artifact
compileOptimized = compileWith [RemoveDeadCode,RemoveNops,FuseLocals,SpecializeGC,FoldIntegers]

-- | Throughput preset for targets with SIMD. Only pure, recognized
-- loops may skip work. Keep the ordinary preset for smaller binaries.
compileFast :: Program -> Either LinkError Artifact
compileFast = compileWith [RemoveDeadCode,RemoveNops,FuseLocals,SpecializeGC,FoldIntegers,
                           ScalarReplace,FastForward,VectorizeScans,TailLoops,InlineSmall,
                           HoistInvariants,ValueNumbering,ReuseExpressions,FuseLocals,FoldIntegers]

-- | Apply the throughput preset, remove unreachable definitions, merge
-- identical private functions and omit debug names. Only live symbols
-- appear in the final index map. Merged symbols share a function index.
compileRelease :: Program -> Either LinkError Artifact
compileRelease p = do
  fast <- compileFast p
  let (m,indices) = compact (validated fast)
      symbols = M.mapMaybe (\i -> M.lookup i indices) (functionIndices fast)
  out <- either (Left . ValidationFailed) Right (validate m)
  pure (Artifact out (encode out) (renderWat out) symbols)

compileWith :: [Pass] -> Program -> Either LinkError Artifact
compileWith passes program = do
  let hosts = hostFunctions program
      defs = procedures program
      names = map fst hosts ++ map symbol defs
  env <- allocate names
  fs <- traverse (lower env) defs
  let public (n,key) = Export n . FuncIdx <$> lookupSymbol env key
  exports <- traverse public (publicFunctions program)
  let res = resources program
      refs (RefFunc i) = [i]
      refs (BlockSig _ ops) = concatMap refs ops
      refs (LoopSig _ ops) = concatMap refs ops
      refs (IfSig _ yes no) = concatMap refs (yes ++ no)
      refs _ = []
      used = S.fromList (concat [concatMap refs ops | Function _ _ ops <- fs])
      known = S.fromList (declaredFunctions res ++ [i | Export _ i <- exports] ++ concatMap snd (elements res))
      implicit = S.toAscList (S.difference used known)
      linked = res {declaredFunctions = declaredFunctions res ++ implicit}
      m = ModuleWith linked (map snd hosts) fs (exports ++ resourceExports program)
      diagnostic e@(At (FuncIdx i) pc _) =
        case drop (fromIntegral i - length hosts) defs of
          f:_ -> InProcedure (symbol f) (location (drop pc (statements f))) (ValidationFailed e)
          [] -> ValidationFailed e
      diagnostic e = ValidationFailed e
      location (Located spanInfo _:_) = Just spanInfo
      location _ = Nothing
  v <- either (Left . diagnostic) Right (validate m)
  out <- if null passes then pure v else either (Left . ValidationFailed) Right (optimizeWith passes v)
  pure (Artifact out (encodeNamed names out) (renderWat out) (M.map FuncIdx env))

lower :: Symbols -> Procedure -> Either LinkError Function
lower funcs proc = do
  let ps = parameters proc
      ls = variables proc
      sig = Signature (map snd ps) (returns proc)
  locals <- either (Left . InProcedure (symbol proc) Nothing) Right (allocate (map fst (ps ++ ls)))
  ops <- traverse (emit locals [] Nothing) (statements proc)
  pure (Function sig (map snd ls) ops)
  where
    emit locals labels origin stmt =
      let resolve e n = either (Left . InProcedure (symbol proc) origin) Right (lookupSymbol e n)
          fn n = FuncIdx <$> resolve funcs n
          local n = LocalIdx <$> resolve locals n
          target n = LabelIdx <$> resolve (M.fromList [(k,i) | (i,Just k) <- reverse (zip [0..] labels)]) n
          inner key = traverse (emit locals (key:labels) origin)
      in case stmt of
        Emit op -> pure op
        Get n -> LocalGet <$> local n
        Set n -> LocalSet <$> local n
        Tee n -> LocalTee <$> local n
        Invoke n -> Call <$> fn n
        TailInvoke n -> ReturnCall <$> fn n
        FunctionRef n -> RefFunc <$> fn n
        Scope key t body -> Block t <$> inner (Just key) body
        Repeat key t body -> Loop t <$> inner (Just key) body
        Choose t yes no -> If t <$> inner Nothing yes <*> inner Nothing no
        Jump n -> Br <$> target n
        JumpIf n -> BrIf <$> target n
        Located info op -> emit locals labels (Just info) op

-- | Create a procedure taking (state, count) and returning the final state.
-- The target takes and returns one i32. A non-positive signed count is
-- a no-op. Each update still performs its original effects in order.
iterateI32 :: Text -> Text -> Procedure
iterateI32 name update = Procedure name [("state",I32),("count",I32)] (Just I32) []
  [ Get "count", Emit (I32Const 0), Emit I32LeS
  , Choose (Just I32) [Get "state"]
      [Get "state", Invoke update, Get "count", Emit (I32Const 1), Emit I32Sub, TailInvoke name]
  ]

-- | Create a procedure taking (state, count, byteOffset). Each new state
-- is written as an i32 into memory 0. Return the final state. A non-positive
-- count is a no-op. Check the entire slice before invoking the update.
-- The caller owns the slice. An update that traps can leave a written prefix.
scanI32 :: Text -> Text -> Procedure
scanI32 name update = Procedure name [("state",I32),("count",I32),("ptr",I32)] (Just I32) []
  (map Emit scanPrefix ++
  [ Repeat "next" Nothing
      [ Get "ptr", Get "state", Invoke update, Tee "state", Emit (Access Store32 (MemArg 2 0))
      , Get "ptr", Emit (I32Const 4), Emit I32Add, Set "ptr"
      , Get "count", Emit (I32Const 1), Emit I32Sub, Tee "count", JumpIf "next"
      ]
  , Get "state"
  ])

-- | Consume each updated state immediately in Wasm without storing a
-- buffer. Arguments are initial state, signed count and initial accumulator.
-- The reducer takes (accumulator, new state). Both calls retain their
-- original order, including traps and host effects.
foldStepsI32 :: Text -> Text -> Text -> Procedure
foldStepsI32 name update reduce =
  Procedure name [("state",I32),("count",I32),("acc",I32)] (Just I32) []
    [ Get "count", Emit (I32Const 0), Emit I32LeS
    , Choose Nothing [Get "acc", Emit Return] []
    , Repeat "fold" Nothing
        [ Get "acc", Get "state", Invoke update, Tee "state", Invoke reduce, Set "acc"
        , Get "count", Emit (I32Const 1), Emit I32Sub, Tee "count", JumpIf "fold" ]
    , Get "acc" ]
