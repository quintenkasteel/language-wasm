{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.ByteString as B
import Data.Either (isLeft)
import Control.Monad (foldM, when)
import Data.Int (Int32)
import qualified Language.WebAssembly.Core as Core
import qualified Language.WebAssembly.Core.AST as W
import qualified Language.WebAssembly.JavaScript as JS
import qualified Language.WebAssembly.Compiler as C
import qualified Language.WebAssembly.Pipeline as P
import qualified Data.Text as T
import qualified Data.Text.Encoding as UTF8
import Language.WebAssembly
import Language.WebAssembly.Numeric (operators, accessInfo)
import qualified Data.Map.Strict as Map
import qualified Language.WebAssembly.SIMD as V
import qualified Language.WebAssembly.Syntax as S
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..))
import System.IO (hClose)
import System.Process (callProcess)
import qualified System.Process as Process
import Test.Hspec
import Test.QuickCheck (property, withMaxSuccess)

add :: Module
add = Module [] [Function (Signature [I32,I32] (Just I32)) []
  [LocalGet (LocalIdx 0), LocalGet (LocalIdx 1), I32Add]] [Export "add" (FuncIdx 0)]

checked :: Module -> IO ValidatedModule
checked = either (fail . show) pure . validate

-- Independent signed LEB128 reader for constant payloads at the end of a function.
readSigned :: B.ByteString -> Maybe Integer
readSigned bs = do
  (x,xs) <- B.uncons bs
  if x < 128
    then if B.null xs then Just (if x < 64 then fromIntegral x else fromIntegral x - 128) else Nothing
    else (fromIntegral (x-128) +) . (128 *) <$> readSigned xs

constantRoundTrip :: ValueType -> Instruction -> Integer -> Bool
constantRoundTrip t op n = case validate m of
  Left _ -> False
  Right v -> let bytes = encode v
                 payload = B.drop 25 (B.take (B.length bytes - 1) bytes)
             in readSigned payload == Just n
  where m = Module [] [Function (Signature [] (Just t)) [] [op]] []

-- An independent evaluator for the total i32 test fragment. Reject any
-- unexpected output rather than interpreting it as an identity.
checkReuse :: Int32 -> Int32 -> Bool -> Bool -> Bool
checkReuse a b takeLeft overwrite =
  let x = LocalIdx 0
      y = LocalIdx 1
      z = LocalIdx 2
      multiply = [LocalGet x,LocalGet y,I32Mul]
      assign = multiply ++ [LocalSet z]
      change = if overwrite then [LocalGet z,LocalSet x] else []
      code = assign ++ [I32Const (if takeLeft then 1 else 0),
        If Nothing change assign,LocalGet z,LocalGet y,LocalGet x,I32Mul,I32Add]
      m = Module [] [Function (Signature [I32,I32] (Just I32)) [I32] code] []
      evaluate ops = snd <$> foldM eval (Map.fromList [(x,a),(y,b),(z,0)],[]) ops
      eval (env,stack) op = case (op,stack) of
        (I32Const n,_) -> Just (env,n:stack)
        (LocalGet i,_) -> do n <- Map.lookup i env
                             pure (env,n:stack)
        (LocalSet i,n:ns) -> Just (Map.insert i n env,ns)
        (LocalTee i,n:_) -> Just (Map.insert i n env,stack)
        (I32Mul,n:k:ns) -> Just (env,k*n:ns)
        (I32Add,n:k:ns) -> Just (env,k+n:ns)
        (If Nothing yes no,n:ns) -> foldM eval (env,ns) (if n == 0 then no else yes)
        _ -> Nothing
      expected = Just [a*b + (if takeLeft && overwrite then a*b else a)*b]
  in case fmap toModule (validate m >>= optimizeWith [ValueNumbering,ReuseExpressions,FuseLocals]) of
    Right (Module _ [Function _ _ ops] _) -> evaluate code == expected && evaluate ops == expected
    _ -> False

main :: IO ()
main = hspec $ do
  describe "integer expression availability" $ do
    it "agrees with wrapping arithmetic after conditional reassignment" $
      property (withMaxSuccess 1000 checkReuse)
    let x = LocalIdx 0
        y = LocalIdx 1
        z = LocalIdx 2
        f ops = Module [] [Function (Signature [I32,I32] (Just I32)) [I32] ops] []
        verify pass input expected =
          fmap toModule (validate (f input) >>= optimizeWith [pass]) `shouldBe` Right (f expected)
        productOps = [LocalGet x,LocalGet y,I32Mul]
        save = productOps ++ [LocalSet z]
        saved = [LocalGet z]
        write i = [I32Const 4,LocalSet i]
    it "shares a commutative expression across both arms of a join" $ do
      let join = [LocalGet x,If Nothing save save]
      verify ReuseExpressions (join ++ [LocalGet y,LocalGet x,I32Mul]) (join ++ saved)
    it "reuses a dominating assignment inside a conditional" $ do
      let choose left = save ++ [LocalGet x,If (Just I32) left [I32Const 0]]
      verify ReuseExpressions (choose productOps) (choose saved)
    it "invalidates the source and result of an expression on either path" $ do
      let changed i = save ++ [LocalGet y,If Nothing (write i) []] ++ productOps
      mapM_ (\i -> verify ReuseExpressions (changed i) (changed i)) [x,y,z]
    it "does not assume a write dominates an early branch" $ do
      let ops = [LocalGet y,If Nothing ([Br (LabelIdx 0)] ++ save) save] ++ productOps
      verify ReuseExpressions ops ops
    it "does not reuse values from a previous loop iteration" $ do
      let ops = save ++ [Loop Nothing (productOps ++ [Drop] ++ write x ++
                  [LocalGet y,BrIf (LabelIdx 0)])] ++ productOps
      verify ReuseExpressions ops ops
    it "preserves both evaluations of possible traps" $ do
      let divide = [LocalGet x,LocalGet y,I32DivS]
          ops = divide ++ [LocalSet z] ++ divide
      verify ReuseExpressions ops ops
    it "moves a single invariant assignment without changing branch depths" $ do
      let body = [LocalGet y,BrIf (LabelIdx 0)]
      verify HoistInvariants [Loop Nothing (save ++ body),LocalGet z]
        (save ++ [Loop Nothing body,LocalGet z])
    it "preserves the stack result of an invariant tee" $
      verify HoistInvariants [Loop (Just I32) (productOps ++ [LocalTee z])]
        (save ++ [Loop (Just I32) saved])
    it "keeps loop-carried inputs and multiply assigned destinations inside" $ do
      let changed i = [Loop Nothing (save ++ [LocalGet y,If Nothing (write i) []]),LocalGet z]
      mapM_ (\i -> verify HoistInvariants (changed i) (changed i)) [x,y,z]
    it "numbers a copied operand even after the original is overwritten" $ do
      let code = [LocalGet x,LocalSet z] ++ productOps ++ [LocalSet x]
      verify ValueNumbering (code ++ [LocalGet y,LocalGet z,I32Mul]) (code ++ [LocalGet x])
    it "meets equivalent values from different paths" $ do
      let branch = [LocalGet x,LocalSet z,LocalGet y,LocalGet z,I32Mul,LocalSet z]
          code = [LocalGet x,If Nothing branch save]
      verify ValueNumbering (code ++ productOps) (code ++ saved)
    it "invalidates values across loop writes, branch exits and unequal joins" $ do
      let loop = Loop Nothing (productOps ++ [Drop] ++ write y ++ [LocalGet x,BrIf (LabelIdx 0)])
          exits = [LocalGet x,If Nothing ([Br (LabelIdx 0)] ++ save) save]
          paths = save ++ [LocalGet x,If Nothing (write z) []]
      mapM_ (\prefix -> let ops = prefix ++ productOps in verify ValueNumbering ops ops)
        [save ++ [loop],exits,paths]
  describe "collection fusion and memory layout" $ do
    let unary ops = C.Procedure "f" [("x",I32)] (Just I32) [] (C.Get "x":map C.Emit ops)
        plus = C.Procedure "add" [("a",I32),("b",I32)] (Just I32) []
          [C.Get "b",C.Get "a",C.Emit I32Add]
        fuseMap ops = P.fuse False "run" (P.MapEach (unary ops) P.Input) plus
        valid p = C.compileFast (C.Program emptyResources{memory=Just (Limits 1 Nothing)}
                   [] [p] [("run","run")] [])
        cols = [("tag",P.Unsigned8),("score",P.Signed16),("id",P.Word64Field)]
    it "recognizes a chain of native callbacks in source order" $ do
      let source = P.FilterEach (unary [I32Const 7,I32GtS])
                 (P.MapEach (unary [I32Const 2,I32Mul,I32Const 1,I32Add]) P.Input)
          expected = P.foldPackedSIMD "run" (0::Int32) [P.MultiplyBy 2,P.AddBy 1,P.KeepAbove 7] P.Sum
      P.fuse True "run" source plus `shouldBe` Just expected
      valid expected `shouldSatisfy` (not . isLeft)
    it "refuses traps, effectful callbacks and incompatible reducers" $ do
      mapM_ (\ops -> fuseMap ops `shouldBe` Nothing)
        [[I32Const 0,I32DivS],[Call (FuncIdx 0)],[I64Const 0,I64Add]]
      P.fuse True "run" P.Input (unary []) `shouldBe` Nothing
    it "projects narrow columns from packed and aligned records" $ do
      let check packed size offset alignment = do
            Just l <- pure (P.layout packed cols)
            P.strideBytes l `shouldBe` size
            P.columnOffset l "score" `shouldBe` Just offset
            Just proc <- pure (P.foldColumn "run" (0::Int32) l "score" [] P.Sum)
            let loads = [m | C.Repeat _ _ body <- C.statements proc,C.Emit (Access Load16S m) <- body]
            loads `shouldBe` [MemArg alignment offset]
            valid proc `shouldSatisfy` (not . isLeft)
            P.foldColumn "run" (0::Int32) l "id" [] P.Sum `shouldBe` Nothing
      check True 11 1 0
      check False 16 2 1
      P.layout True [] `shouldBe` Nothing
      P.layout False (cols ++ cols) `shouldBe` Nothing
  describe "record scalar replacement" $ do
    let t = TypeIdx 0
        r = emptyResources{recTypes=[Struct [Field I32 True,Field I64 False]]}
        ref = LocalIdx 0
        get = LocalGet ref
        build extra ops = ModuleWith r [Import "host" "f" (Signature [] (Just I32))]
          [Function (Signature [] (Just I32)) (Ref Nullable t:extra) ops] []
        args = [Call (FuncIdx 0),I64Const 5]
        prefix = args ++ [StructNew t,LocalSet ref]
        readField = [get,StructGet t 0]
        run m = fmap toModule (validate m >>= optimizeWith [ScalarReplace])
    it "stores fields in reverse stack order and preserves effectful initialization" $ do
      let arm = [LocalGet (LocalIdx 1)]
          original = prefix ++ [I32Const 0,If (Just I32) readField readField]
          reduced = args ++ [LocalSet (LocalIdx 2),LocalSet (LocalIdx 1),I32Const 0,If (Just I32) arm arm]
      run (build [] original) `shouldBe` Right (build [I32,I64] reduced)
    it "keeps aliased, mutated or reassigned objects" $ do
      let cases = [[get,Drop],[get,I32Const 42,StructSet t 0],[RefNull t,LocalSet ref]]
          unchanged ops = let m = build [] (prefix ++ ops ++ readField) in run m `shouldBe` Right m
      mapM_ unchanged cases
    it "follows copies into nested reads but preserves escaping aliases" $ do
      let alias = LocalIdx 1
          ls = [Ref Nullable t]
          copy = prefix ++ [get,LocalSet alias]
          arm = [LocalGet alias,StructGet t 0]
          reduced = [LocalGet (LocalIdx 2)]
          choose xs = [I32Const 1,If (Just I32) xs xs]
          escape = build ls (copy ++ [LocalGet alias,Drop] ++ arm)
      run (build ls (copy ++ choose arm)) `shouldBe` Right (build (ls ++ [I32,I64])
        (args ++ [LocalSet (LocalIdx 3),LocalSet (LocalIdx 2)] ++ choose reduced))
      run escape `shouldBe` Right escape
  describe "release function merging" $ do
    let proc name = C.Procedure name [] Nothing []
        helper name = proc name [C.Emit Unreachable]
        entry = proc "entry" [C.Invoke "a",C.Invoke "b"]
        program r es = C.Program r [] [helper "a",helper "b",entry] (("entry","entry"):es) []
        compileIt = either (fail . show) pure . C.compileRelease
    it "shares identical private definitions and remaps calls and symbols" $ do
      a <- compileIt (program emptyResources [])
      C.functionIndices a `shouldBe` Map.fromList [("a",FuncIdx 0),("b",FuncIdx 0),("entry",FuncIdx 1)]
      let Module _ defs _ = toModule (C.validated a)
      map (\(Function _ _ ops) -> ops) defs `shouldBe` [[Unreachable],[Call (FuncIdx 0),Call (FuncIdx 0)]]
      decode (C.wasm a) `shouldBe` Right (toModule (C.validated a))
    it "preserves the identity of exported, table-visible and declared functions" $ do
      let tableRes = emptyResources{table=Just (Limits 2 Nothing),elements=[(0,[FuncIdx 0,FuncIdx 1])]}
          declared = emptyResources{declaredFunctions=[FuncIdx 0,FuncIdx 1]}
          distinct p = do
            a <- compileIt p
            C.functionIndices a `shouldBe` Map.fromList [("a",FuncIdx 0),("b",FuncIdx 1),("entry",FuncIdx 2)]
      mapM_ distinct [program emptyResources [("a","a"),("b","b")],program tableRes [],program declared []]
    it "reduces repeated private code even with debug names excluded from both sizes" $ do
      let names = [T.pack ("helper" ++ show n) | n <- [1..128::Int]]
          unary name = C.Procedure name [("x",I32)] (Just I32) []
          ops = concat (replicate 4 [C.Emit (I32Const 31),C.Emit I32Mul,C.Emit (I32Const 19),C.Emit I32Xor])
          functions = [unary name (C.Get "x":ops) | name <- names]
          root = unary "root" (C.Get "x":map C.Invoke names)
          p = C.Program emptyResources [] (root:functions) [("run","root")] []
      fast <- either (fail . show) pure (C.compileFast p)
      compact <- compileIt p
      let bytes = encode . C.validated
      B.length (bytes compact) `shouldSatisfy` (< B.length (bytes fast))
      decode (bytes compact) `shouldBe` Right (toModule (C.validated compact))
  describe "multi-value control" $ do
    let pair = FunctionType [] [I32,I64]
        pairModule ops = Module [] [Function pair [] ops] []
    it "checks the result order at the implicit return label" $
      validate (pairModule [I64Const 0,I32Const 1,Br (LabelIdx 0)]) `shouldSatisfy` isLeft
    it "branches with two results through an indexed block" $ do
      let m = pairModule [BlockSig pair [I32Const 7,I64Const 9,Br (LabelIdx 0)]]
      v <- checked m
      parseWat (renderWat v) `shouldBe` Right m
      decode (encode v) `shouldBe` Right m
    it "rejects a loop branch missing its parameter" $
      validate (pairModule [I32Const 1, LoopSig (FunctionType [I32] [I32,I64]) [Drop,Br (LabelIdx 0)]])
        `shouldSatisfy` isLeft
  describe "structured WAT" $ do
    it "keeps quoted identifiers attached to their dollar sign" $
      (S.parseTree "(module (func $\"a\\u{20}b\"))" >>= \tree ->
        either (Left . SyntaxError . show) Right (S.renderTree tree))
        `shouldBe` Right "(module (func $\"a b\"))"
    it "prevents a malformed atom from injecting a sibling" $
      S.renderTree (S.A "x) (func") `shouldSatisfy` isLeft
    it "preserves arbitrary byte strings" $ property $ \xs ->
      let n = S.Q (B.pack xs)
      in case S.renderTree n of
           Right s -> S.parseTree s == Right n
           Left _ -> False
  describe "compiler API" $ do
    let sig = Signature [I32] (Just I32)
        host = ("host",Import "env" "host" sig)
        fn n body = C.Procedure n [("x",I32)] (Just I32) [] body
        program defs = C.Program emptyResources [host] defs [("main","main")] []
        origin = C.SourceSpan "Main.canopy" 10 5 10 12
    it "resolves forward calls after imports and writes names" $ do
      let defs = [fn "main" [C.Get "x",C.Invoke "later"],fn "later" [C.Get "x",C.TailInvoke "host"]]
      out <- either (fail . show) pure (C.compile (program defs))
      Map.lookup "later" (C.functionIndices out) `shouldBe` Just (FuncIdx 2)
      decode (C.wasm out) `shouldBe` Right (toModule (C.validated out))
      parseWat (C.wat out) `shouldBe` Right (toModule (C.validated out))
    it "preserves source locations in stack errors" $
      C.compile (program [fn "main" [C.Located origin (C.Emit I32Add)]])
        `shouldBe` Left (C.InProcedure "main" (Just origin) (C.ValidationFailed (At (FuncIdx 1) 0 Underflow)))
    it "rejects duplicate names" $
      C.compile (program [fn "host" []]) `shouldBe` Left (C.DuplicateSymbol "host")
    it "diagnoses missing symbols" $
      C.compile (program [fn "main" [C.Located origin (C.Invoke "absent")]])
        `shouldBe` Left (C.InProcedure "main" (Just origin) (C.UnknownSymbol "absent"))
    it "counts anonymous conditional labels" $ do
      let body = [C.Scope "outer" Nothing [C.Get "x",C.Choose Nothing [C.Jump "outer"] []], C.Get "x"]
      out <- either (fail . show) pure (C.compile (program [fn "main" body]))
      C.wat out `shouldSatisfy` T.isInfixOf "br 1"
  describe "release reachability" $ do
    let proc name = C.Procedure name [] Nothing []
        link r fs = C.Program r [("host",Import "env" "host" (Signature [] Nothing))]
                      fs [("entry","entry")] []
        release p = either (fail . show) pure (C.compileRelease p)
    it "remaps exports, start, table entries and references after removing a dead cycle" $ do
      let r = emptyResources{recTypes=[FuncType (Signature [] Nothing)],start=Just (FuncIdx 3),table=Just (Limits 1 Nothing),
                             elements=[(0,[FuncIdx 4])]}
          fs = [proc "dead" [C.Invoke "lost"],proc "lost" [C.Invoke "dead"],
                proc "boot" [],proc "slot" [],proc "target" [],
                proc "entry" [C.Scope "scope" Nothing [C.FunctionRef "target",C.Emit Drop]]]
      a <- release (link r fs)
      C.functionIndices a `shouldBe` Map.fromList (zip ["host","boot","slot","target","entry"] (map FuncIdx [0..]))
      let ModuleWith res _ defs es = toModule (C.validated a)
      start res `shouldBe` Just (FuncIdx 1)
      elements res `shouldBe` [(0,[FuncIdx 2])]
      declaredFunctions res `shouldBe` [FuncIdx 3]
      es `shouldBe` [Export "entry" (FuncIdx 4)]
      last defs `shouldBe` Function (Signature [] Nothing) [] [Block Nothing [RefFunc (FuncIdx 3),Drop]]
      decode (C.wasm a) `shouldBe` Right (toModule (C.validated a))
    it "keeps nested calls and non-self tail calls while retaining unused imports" $ do
      let fs = [proc "dead" [],proc "leaf" [C.Emit Unreachable],
                proc "middle" [C.TailInvoke "leaf"],
                proc "entry" [C.Emit (I32Const 1), C.Choose Nothing [C.Invoke "middle"] []]]
      a <- release (link emptyResources fs)
      let Module _ defs _ = toModule (C.validated a)
      C.functionIndices a `shouldBe` Map.fromList (zip ["host","leaf","middle","entry"] (map FuncIdx [0..]))
      map (\(Function _ _ ops) -> ops) defs `shouldBe`
        [[Unreachable],[ReturnCall (FuncIdx 1)],[I32Const 1,If Nothing [Call (FuncIdx 2)] []]]
    it "drops an inlined helper and omits the debug section" $ do
      let p = link emptyResources [proc "unused" [],proc "entry" [C.Invoke "helper"],proc "helper" []]
      a <- release p
      C.functionIndices a `shouldBe` Map.fromList [("host",FuncIdx 0),("entry",FuncIdx 1)]
      C.wasm a `shouldBe` encode (C.validated a)
  describe "fast-forwarding pure iterations" $ do
    let program body = C.Program emptyResources
          [("log", Import "host" "log" (Signature [I32] Nothing))]
          [C.Procedure "step" [("x",I32)] (Just I32) [] body, C.iterateI32 "run" "step"]
          [("run","run")] []
        increment = [C.Get "x", C.Emit (I32Const 12), C.Emit I32Add]
        generate = C.compileWith [FastForward]
    it "reduces a pure additive loop to wrapping arithmetic with import offsets" $ do
      out <- either (fail . show) pure (generate (program increment))
      C.wat out `shouldSatisfy` T.isInfixOf "i32.mul"
      C.wat out `shouldSatisfy` (not . T.isInfixOf "return_call")
      decode (C.wasm out) `shouldBe` Right (toModule (C.validated out))
      parseWat (C.wat out) `shouldBe` Right (toModule (C.validated out))
    it "keeps host callbacks, possible traps and nonlinear updates" $ do
      let cases = [[C.Get "x",C.Invoke "log"] ++ increment,
                   [C.Get "x",C.Emit (I32Const 0),C.Emit I32DivS],
                   [C.Get "x",C.Get "x",C.Emit I32Mul]]
      mapM_ (\body -> fmap C.wasm (generate (program body)) `shouldBe` fmap C.wasm (C.compile (program body))) cases
    it "does not replace a tail call to a different procedure" $ do
      let p = program increment
          other = C.Procedure "other" [("x",I32),("n",I32)] (Just I32) [] [C.Get "n"]
          changed = p { C.procedures = take 1 (C.procedures p) ++
                         [(C.iterateI32 "other" "step"){C.symbol="run"},other] }
      fmap C.wasm (generate changed) `shouldBe` fmap C.wasm (C.compile changed)
  describe "SIMD scan recognition" $ do
    let program body = C.Program emptyResources{memory=Just (Limits 1 Nothing)} []
          [C.Procedure "step" [("x",I32)] (Just I32) [] body, C.scanI32 "scan" "step"]
          [("scan","scan")] [ExportMemory "memory"]
        addStep n = [C.Get "x", C.Emit (I32Const n), C.Emit I32Add]
        generate body = C.compileWith [VectorizeScans] (program body)
    it "vectorizes pure wrapping additions and preserves binary and text round trips" $ do
      let verify n = do
            out <- either (fail . show) pure (generate (addStep n))
            C.wat out `shouldSatisfy` T.isInfixOf "v128.store"
            decode (C.wasm out) `shouldBe` Right (toModule (C.validated out))
            parseWat (C.wat out) `shouldBe` Right (toModule (C.validated out))
      mapM_ verify [0,1,-1,minBound,maxBound]
    integrationMode <- runIO (lookupEnv "WASM_INTEGRATION")
    when (integrationMode == Just "1") $ it "matches signed JS arithmetic across all vector tails and offsets" $ do
      let verify n = do
            out <- either (fail . show) pure (generate (addStep n))
            callProcess "node" ["test/scan.mjs", show (B.unpack (C.wasm out)), show n]
      mapM_ verify [0,1,-1,minBound,maxBound,-334455]
    it "round trips affine vector instructions including a negative scale" $ do
      let body = addStep 3 ++ [C.Emit (I32Const (-4)), C.Emit I32Mul, C.Emit (I32Const 7), C.Emit I32Sub]
      out <- either (fail . show) pure (generate body)
      C.wat out `shouldSatisfy` T.isInfixOf "i32x4.mul"
      decode (C.wasm out) `shouldBe` Right (toModule (C.validated out))
      parseWat (C.wat out) `shouldBe` Right (toModule (C.validated out))
    it "retains scalar calls for traps, effects and nonlinear steps" $ do
      let cases = [[C.Get "x",C.Emit (I32Const 0),C.Emit I32DivS],
                   [C.Emit MemorySize,C.Emit Drop] ++ addStep 12,
                   [C.Get "x",C.Get "x",C.Emit I32Mul]]
      mapM_ (\body -> fmap C.wasm (generate body) `shouldBe` fmap C.wasm (C.compile (program body))) cases
  describe "call optimizations" $ do
    let x = LocalIdx 0
        y = LocalIdx 1
        self = FuncIdx 0
        unary = Signature [I32] (Just I32)
        runPass p fs = fmap toModule (validate (Module [] fs []) >>= optimizeWith [p])
    it "assigns tail arguments in reverse stack order and shifts function branches" $ do
      let f = Function (Signature [I32,I32] (Just I32)) []
          src = [LocalGet x,LocalGet y,BrIf (LabelIdx 0),Drop,
                 LocalGet y,LocalGet x,ReturnCall self]
          dst = [LocalGet x,LocalGet y,BrIf (LabelIdx 1),Drop,
                 LocalGet y,LocalGet x,LocalSet y,LocalSet x,Br (LabelIdx 0)]
      runPass TailLoops [f src] `shouldBe` Right (Module [] [f [Loop (Just I32) dst]] [])
    it "keeps inner labels and shifts only escaping table targets" $ do
      let f = Function unary []
          choices label = Block (Just I32)
            [LocalGet x,LocalGet x,BrTable [LabelIdx 0] (LabelIdx label)]
      runPass TailLoops [f [choices 1,ReturnCall self]] `shouldBe`
        Right (Module [] [f [Loop (Just I32) [choices 2,LocalSet x,Br (LabelIdx 0)]]] [])
    it "does not reuse locals that must be reset on recursive entry" $ do
      let f = Function unary [I32] [LocalGet y,ReturnCall self]
      runPass TailLoops [f] `shouldBe` Right (Module [] [f] [])
    it "inlines unary expressions without extra locals" $ do
      let ops = [LocalGet x,I32Const 3,I32Mul]
          helper = Function unary [] ops
          caller = Function unary [] [LocalGet x,Call self]
      runPass InlineSmall [helper,caller] `shouldBe` Right (Module [] [helper,helper] [])
    it "inlines twice using one scratch area with freshly cleared locals" $ do
      let helper = Function unary [I32] [LocalGet y,LocalGet x,LocalSet y]
          caller = Function unary [] [LocalGet x,Call self,Call self]
          z = LocalIdx 2
          expansion = [LocalSet y,I32Const 0,LocalSet z,LocalGet z,LocalGet y,LocalSet z]
          expected = Function unary [I32,I32] (LocalGet x:expansion ++ expansion)
      runPass InlineSmall [helper,caller] `shouldBe` Right (Module [] [helper,expected] [])
    it "bounds expansion and preserves potentially trapping arithmetic" $ do
      let helper = Function unary [] [LocalGet x,I32Const 0,I32DivS]
          caller = Function unary [] (LocalGet x:replicate 100 (Call self))
      case runPass InlineSmall [helper,caller] of
        Right (Module _ [_,Function _ _ ops] _) -> do
          ops `shouldContain` [I32DivS]
          ops `shouldContain` [Call self]
          length ops `shouldSatisfy` (<=165)
        _ -> expectationFailure "inline pass failed validation"
  describe "bounded GC specialization" $ do
    let ty = TypeIdx 0
        record mut = emptyResources{recTypes=[Struct [Field I32 mut]]}
        build mut ops = ModuleWith (record mut) []
          [Function (Signature [I32] (Just I32)) [] ops] []
        get = LocalGet (LocalIdx 0)
        box = [get,StructNew ty,StructGet ty 0]
        runPass m = fmap toModule (validate m >>= optimizeWith [SpecializeGC])
    it "eliminates immutable fields and combines wrapping offsets" $ property $ withMaxSuccess 1000 $
      \a b -> runPass (build False (box ++ [I32Const a,I32Add,I32Const b,I32Add]))
        == Right (build False ([get] ++ if a+b==0 then [] else [I32Const (a+b),I32Add]))
    it "leaves mutable structs alone" $
      runPass (build True box) `shouldBe` Right (build True box)
    it "preserves null dereferences, division traps and unknown branches" $ do
      let cases = [box ++ [Drop,RefNull ty,StructGet ty 0],
                   box ++ [I32Const 0,I32DivS],
                   box ++ [If (Just I32) [I32Const 1] [I32Const 2]]]
      mapM_ (\ops -> runPass (build False ops) `shouldBe` Right (build False ops)) cases
    it "discards speculative changes on unbounded recursion" $ do
      let m = build False (box ++ [ReturnCall (FuncIdx 0)])
      runPass m `shouldBe` Right m
    it "retains host calls in order even when their arguments can be folded" $ do
      let m ops = ModuleWith (record False) [Import "h" "log" (Signature [I32] Nothing)]
            [Function (Signature [I32] (Just I32)) [] ops] []
          rest = [Call (FuncIdx 0),I32Const 3,Call (FuncIdx 0),get]
      runPass (m (box ++ rest)) `shouldBe` Right (m (get:rest))
    it "keeps references that escape to the caller" $ do
      let m = ModuleWith (record False) []
            [Function (Signature [I32] (Just (Ref NonNull ty))) [] [get,StructNew ty]] []
      runPass m `shouldBe` Right m
  describe "transformations" $ do
    let foldBody ty input expected =
          let make ops = Module [Import "host" "value" (Signature [] (Just ty))]
                    [Function (Signature [] (Just ty)) [] ops] []
          in fmap toModule (validate (make input) >>= optimizeWith [FoldIntegers])
               `shouldBe` Right (make expected)
    it "preserves host evaluation through identities and absorbing constants" $ do
      let call = Call (FuncIdx 0)
      foldBody I32 [call,I32Const 0,I32Add,I32Const 1,I32DivS] [call]
      foldBody I64 [call,I64Const 64,I64ShrU,I64Const (-1),I64And] [call]
      foldBody I32 [call,I32Const 0,I32Mul] [call,Drop,I32Const 0]
      foldBody I64 [call,I64Const (-1),I64Or] [call,Drop,I64Const (-1)]
    it "preserves a potential trap even when the result is discarded" $ do
      let trap = [I32Const minBound,I32Const (-1),I32DivS]
      foldBody I32 (trap ++ [I32Const 0,I32And]) (trap ++ [Drop,I32Const 0])
    it "masks shift distances and distinguishes arithmetic and logical shifts" $ do
      foldBody I32 [I32Const (-1),I32Const (-1),I32ShrU] [I32Const 1]
      foldBody I64 [I64Const minBound,I64Const 127,I64ShrS] [I64Const (-1)]
      foldBody I64 [I64Const (-1),I64Const 65,I64ShrU] [I64Const maxBound]
      foldBody I32 [I32Const minBound,I32Const 33,I32Rotl] [I32Const 1]
      foldBody I64 [I64Const 1,I64Const 1,I64Rotr] [I64Const minBound]
      foldBody I32 [I32Const 3,I32Const 5,I32Xor,I32Const 7,I32And] [I32Const 6]
    it "folds arithmetic modulo 2^32" $ property $ withMaxSuccess 1000 $
      \a b -> let f xs = Module [] [Function (Signature [] (Just I32)) [] xs] []
               in fmap toModule (validate (f [I32Const a,I32Const b,I32Sub]) >>= optimize)
                   == Right (f [I32Const (a-b)])
    it "preserves integer traps" $ do
      let raw = Module [] [Function (Signature [] (Just I32)) [] [I32Const 1,I32Const 0,I32DivS]] []
      fmap toModule (validate raw >>= optimize) `shouldBe` Right raw
    it "rechecks user passes" $ (validate add >>= transform (const [])) `shouldSatisfy` isLeft
    it "fuses locals and prunes nested unreachable code" $ do
      let m ops = Module [] [Function (Signature [] (Just I32)) [I32] [Block (Just I32) ops]] []
          i = LocalIdx 0
      fmap toModule (validate (m [Nop,I32Const 42,LocalSet i,LocalGet i,Return,Nop]) >>= optimize)
        `shouldBe` Right (m [I32Const 42,LocalTee i,Return])
  describe "Core 3.0" $ do
    it "builds and edits indexed modules without parsing source" $ do
      let ast = W.emptyModule
            { W.groups = [[W.Sub True [] (W.Function [] [W.I64])]]
            , W.imports = [("env","mem",W.MemoryType (W.Limits False 1 Nothing))]
            , W.memories = [W.Limits True 1 Nothing]
            , W.functions = [0]
            , W.bodies = [W.Body [] [W.Indexed W.MemorySize 1]]
            , W.exports = [("size",W.Functions,0)]
            }
      v <- either (fail . show) pure (Core.fromAST ast)
      Core.fromBinary (Core.coreBytes v) `shouldBe` Right v
      JS.coreManifest v `shouldSatisfy` either (const False) (T.isInfixOf "resources")
      Core.fromAST ast{W.bodies=[W.Body [] [W.Indexed W.MemorySize 0]]} `shouldSatisfy` isLeft
    it "rejects invalid GC and bulk operands before encoding" $ do
      let bad op = Core.fromAST W.emptyModule
            { W.groups=[[W.Sub True [] (W.Function [] [])]]
            , W.functions=[0],W.bodies=[W.Body [] [W.Unreachable,op]] }
      mapM_ (\op -> bad op `shouldSatisfy` isLeft)
        [W.Managed W.ArrayNew [0],W.Bulk W.DataDrop [0],W.Indexed W.Throw 0,W.Bulk W.MemoryCopy []]
    it "rejects adjacent WAT strings and overflowing floats" $ do
      Core.fromWat "(data\"x\")" `shouldSatisfy` isLeft
      Core.fromWat "(func (f32.const 1e39) drop)" `shouldSatisfy` isLeft
    it "preserves multivalue, memory64, multi-memory and exception sections" $ do
      let wat = "(module (memory i64 1) (memory 2) (tag (param i32)) (func (result i32 i64) i32.const 0 i64.const 1))"
      m <- Core.assemble Core.Wasm3 wat >>= either (fail . show) pure
      printed <- Core.disassemble m >>= either (fail . show) pure
      rebuilt <- Core.assemble Core.Wasm3 printed >>= either (fail . show) pure
      Core.coreBytes rebuilt `shouldBe` Core.coreBytes m
      Core.checkBinary Core.Wasm1 (Core.coreBytes m) >>= (`shouldSatisfy` isLeft)
    it "preserves custom metadata and validates the augmented module" $ do
      m <- checked add >>= Core.verifyNative Core.Wasm3 >>= either (fail . show) pure
      n <- either (fail . show) pure (Core.appendCustom "canopy" "meta" m)
      fmap (map Core.sectionId) (Core.sections n) `shouldBe` Right [1,3,7,10,0]
      Core.checkBinary Core.Wasm3 (Core.coreBytes n) `shouldReturn` Right n
  describe "SIMD" $ do
    it "round trips all standard and relaxed operations" $ do
      Map.size V.byOpcode `shouldBe` 256
      v <- checked vectorModule
      decode (encode v) `shouldBe` Right vectorModule
      parseWat (renderWat v) `shouldBe` Right vectorModule
    it "rejects a lane beyond the vector" $
      buildModule [] [("bad",Function (Signature [V128] (Just I32)) []
        [LocalGet (LocalIdx 0),Simd "i32x4.extract_lane" Nothing [4]])] `shouldSatisfy` isLeft
  describe "managed types" $ do
    it "round trips a recursive group with typed calls" $ do
      v <- gcExample
      decode (encode v) `shouldBe` Right (toModule v)
      parseWat (renderWat v) `shouldBe` Right (toModule v)
    let invalid ops = validate (ModuleWith (emptyResources {recTypes = [Struct [Field I32 False]]})
          [] [Function (Signature [] Nothing) [] ops] []) `shouldSatisfy` isLeft
        i = TypeIdx 0
    let arrays = emptyResources {recTypes = [Array (Field I32 True),Array (Field I32 False),Array (Field F64 True)]}
        arrayModule ops = ModuleWith arrays [] [Function (Signature [] Nothing) [] ops] []
        j = TypeIdx 1
        copy dst src = [RefNull dst,I32Const 0,RefNull src,I32Const 0,I32Const 0,ArrayCopy dst src]
    it "round trips fixed arrays and copies between distinct array types" $ do
      let m = arrayModule [I32Const 1,I32Const 2,ArrayNewFixed i 2,I32Const 0,
                           I32Const 3,ArrayNewFixed j 1,I32Const 0,I32Const 1,ArrayCopy i j]
      v <- checked m
      decode (encode v) `shouldBe` Right m
      parseWat (renderWat v) `shouldBe` Right m
    it "rejects immutable destinations and mismatched element types" $ do
      validate (arrayModule (copy j i)) `shouldSatisfy` isLeft
      validate (arrayModule (copy i (TypeIdx 2))) `shouldSatisfy` isLeft
    it "checks fixed array operands without allocating a count-sized list" $ do
      validate (arrayModule [I64Const 0,ArrayNewFixed i 1,Drop]) `shouldSatisfy` isLeft
      validate (arrayModule [ArrayNewFixed i maxBound,Drop]) `shouldSatisfy` isLeft
      _ <- checked (arrayModule [Unreachable,ArrayNewFixed i maxBound,Drop])
      pure ()
    it "rejects immutable field writes" $ invalid [RefNull i,I32Const 1,StructSet i 0]
    it "rejects unknown fields" $ invalid [RefNull i,StructGet i 1,Drop]
    it "rejects array operations on records" $ invalid [RefNull i,ArrayLen,Drop]
    it "checks required fields" $ invalid [StructNew i,Drop]
    it "rejects undeclared ref.func" $ invalid [RefFunc (FuncIdx 0),Drop]
  describe "WAT" $ do
    it "resolves named operands and nested comments" $
      parseWat "(module (;a (;b;) ;) (func $f (export \"add\") (param $x i32) (param $y i32) (result i32) (i32.add (local.get $x) (local.get $y))))"
        `shouldBe` Right add
    it "handles named branches and folded control" $
      parseWat "(module (func (block $b (br $b))))"
        `shouldBe` Right (Module [] [Function (Signature [] Nothing) [] [Block Nothing [Br (LabelIdx 0)]]] [])
    it "rejects unresolved functions" $ parseWat "(module (func call $missing))" `shouldSatisfy` isLeft
    it "rejects duplicate locals" $ parseWat "(module (func (param $x i32) (local $x i32)))" `shouldSatisfy` isLeft
    it "rejects trailing text" $ parseWat "(module) wat" `shouldSatisfy` isLeft
    it "rejects truncated if" $ parseWat "(module (func if))" `shouldSatisfy` isLeft
    it "rejects invalid utf8" $ parseWatBytes (B.pack [255]) `shouldSatisfy` isLeft
    it "round trips binary data and resource fields" $ do
      m <- checked resourceModule
      parseWat (renderWat m) `shouldBe` Right resourceModule
  describe "module resources" $ do
    it "rejects memory access without a memory" $
      buildModule [] [("f",Function (Signature [] Nothing) [] [MemorySize,Drop])]
        `shouldBe` Left (At (FuncIdx 0) 0 MissingMemory)
    it "rejects an oversized memory" $
      validate (ModuleWith (emptyResources {memory = Just (Limits 65537 Nothing)}) [] [] [])
        `shouldSatisfy` isLeft
    it "rejects writes to immutable globals" $
      validate (ModuleWith (emptyResources {globals = [Global I32 False (I32Const 0)]}) []
        [Function (Signature [] Nothing) [] [I32Const 1,GlobalSet (GlobalIdx 0)]] [])
        `shouldSatisfy` isLeft
    it "rejects missing start functions" $
      validate (ModuleWith (emptyResources {start = Just (FuncIdx 0)}) [] [] []) `shouldSatisfy` isLeft
    it "round trips the resource module" $ do
      v <- checked resourceModule
      decode (encode v) `shouldBe` Right resourceModule
  describe "binary decoder" $ do
    let header = B.pack [0,97,115,109,1,0,0,0]
        malformed bytes = it ("rejects " ++ show bytes) $
          decode (header <> B.pack bytes) `shouldSatisfy` isLeft
    malformed [1,6,1,96,1,100,1,0]
    malformed [1,1,0,1,1,0]
    malformed [1,2,0,0]
    malformed [3,2,1,0]
    malformed [0,2,1,255]
    malformed [1,0x80,0x80,0x80,0x80,0x80,0]
    malformed [1,0x80,0x80,0x80,0x80,0x10]
    malformed [10,4,1,2,0,11]
    it "skips framed custom metadata" $
      decode (header <> B.pack [0,3,1,97,1]) `shouldBe` Right (Module [] [] [])
    it "round trips arbitrary f32 and f64 bit patterns" $ property $ withMaxSuccess 1000 $
      \a b -> let m = Module [] [Function (Signature [] Nothing) []
                       [F32Const a,Drop,F64Const b,Drop]] []
               in fmap (decode . encode) (validate m) == Right (Right m)
    it "rejects truncated bodies" $ do
      m <- checked add
      decode (B.init (encode m)) `shouldSatisfy` isLeft
  describe "control frames" $ do
    let bad ops e = buildModule [] [("f",Function (Signature [] Nothing) [] ops)]
          `shouldBe` Left (At (FuncIdx 0) 0 e)
    it "rejects bad label depths" $ bad [Br (LabelIdx 1)] (UnknownLabel (LabelIdx 1))
    it "validates instructions after a branch" $
      bad [Block Nothing [Unreachable,I32Const 0,I64Add]] (Inside 2 (Mismatch I64 I32))
    it "keeps outer operands inaccessible" $
      buildModule [] [("f",Function (Signature [] Nothing) [] [I32Const 1,Block Nothing [Drop]])]
        `shouldBe` Left (At (FuncIdx 0) 1 (Inside 0 Underflow))
    it "requires compatible table destinations" $
      bad [Block (Just I32) [I32Const 0,BrTable [LabelIdx 1] (LabelIdx 0)]] (Inside 1 BadBranchTable)
    it "accepts a polymorphic unreachable stack" $ do
      _ <- checked (Module [] [Function (Signature [] (Just I32)) [] [Unreachable,I32Add]] [])
      pure ()
  describe "validation" $ do
    let f = FuncIdx 0
        check ops = validate (Module [] [Function (Signature [] Nothing) [] ops] [])
        bad ops e = it (show ops) (check ops `shouldBe` Left e)
    bad [I32Add] (At f 0 Underflow)
    bad [Drop] (At f 0 Underflow)
    bad [I32Const 1,I64Const 0,I32Add] (At f 2 (Mismatch I32 I64))
    bad [LocalGet (LocalIdx 0)] (At f 0 (UnknownLocal (LocalIdx 0)))
    bad [Call (FuncIdx 1)] (At f 0 (UnknownFunction (FuncIdx 1)))
    bad [I32Const 1] (WrongResult f [] [I32])
    it "rejects missing results" $
      buildModule [] [("f",Function (Signature [] (Just I32)) [] [])]
        `shouldBe` Left (WrongResult f [I32] [])
    it "rejects unknown exports" $
      validate (Module [] [] [Export "x" f]) `shouldBe` Left (UnknownExport "x" f)
    it "rejects duplicate export names" $
      validate (Module [Import "a" "b" (Signature [] Nothing)] [] [Export "x" f,Export "x" f])
        `shouldBe` Left (DuplicateExport "x")
    it "checks mixed arguments in pop order and counts imports" $
      buildModule [Import "h" "g" (Signature [I32,I64] Nothing)]
        [("f", Function (Signature [] Nothing) [] [I64Const 0,I32Const 1,Call f])]
        `shouldBe` Left (At (FuncIdx 1) 2 (Mismatch I64 I32))
    it "checks tee type" $
      buildModule [] [("x",Function (Signature [] Nothing) [I64] [I32Const 0, LocalTee (LocalIdx 0)])]
        `shouldBe` Left (At f 1 (Mismatch I64 I32))
    it "allows forward references" $ do
      let sig = Signature [] Nothing
      _ <- checked (Module [] [Function sig [] [Call (FuncIdx 1)], Function sig [] []] [])
      pure ()
  describe "builder and encoding" $ do
    it "lowers typed addition" $
      fmap toModule (buildModule [] [exported "add" [I32,I32] (Add (Get32 (LocalIdx 0)) (Get32 (LocalIdx 1)))])
        `shouldBe` Right add
    it "preserves operand order" $
      compileExpr (Sub (Mul (Const64 7) (Const64 3)) (Const64 2))
        `shouldBe` [I64Const 7,I64Const 3,I64Mul,I64Const 2,I64Sub]
    it "emits a header alone for the empty module" $ do
      m <- checked (Module [] [] [])
      encode m `shouldBe` B.pack [0,97,115,109,1,0,0,0]
    it "matches the addition WAT fixture" $ do
      m <- checked add
      golden <- B.readFile "test/golden/add.wat"
      UTF8.encodeUtf8 (renderWat m) `shouldBe` golden
    it "matches WABT binary output" $ do
      m <- checked add
      encode m `shouldBe` B.pack
        [0,97,115,109,1,0,0,0,1,7,1,96,2,127,127,1,127,3,2,1,0,7,7,1,3,97,100,100,0,0,
         10,9,1,7,0,32,0,32,1,106,11]
    it "round trips i32 immediates" $ property $ withMaxSuccess 1000 $
      \n -> constantRoundTrip I32 (I32Const n) (toInteger n)
    it "round trips i64 immediates" $ property $ withMaxSuccess 1000 $
      \n -> constantRoundTrip I64 (I64Const n) (toInteger n)
  run <- runIO (lookupEnv "WASM_INTEGRATION")
  when (run == Just "1") $
    it "agrees with WABT on every integer folding edge case, including traps" integerParity
  describe "JavaScript ABI" $ do
    it "rejects a v128 crossing the JS boundary" $ do
      m <- checked (Module [] [Function (Signature [V128] Nothing) [] []] [Export "bad" (FuncIdx 0)])
      JS.manifest m `shouldBe` Left (JS.UnsupportedBoundaryType "bad" V128)
    it "rejects conflicting host declarations" $ do
      let host t = Import "host" "x" (Signature [t] Nothing)
      m <- checked (Module [host I32,host I64] [] [])
      JS.manifest m `shouldBe` Left (JS.AmbiguousImport "host" "x")
    it "allows internal GC and exported scalars" $ do
      v <- gcExample
      JS.manifest v `shouldSatisfy` either (const False) (T.isInfixOf "apply")
  when (run == Just "1") $ it "checks an imported JS memory through the Core AST" $ do
    let ast = W.emptyModule
          { W.groups = [[W.Sub True [] (W.Function [] [W.I32])]]
          , W.imports = [("host","memory",W.MemoryType (W.Limits False 1 (Just 3)))]
          , W.functions = [0]
          , W.bodies = [W.Body [] [W.Indexed W.MemorySize 0]]
          , W.exports = [("size",W.Functions,0)]
          }
    core <- either (fail . show) pure (Core.fromAST ast)
    abi <- either (fail . show) pure (JS.coreManifest core)
    callProcess "node" ["test/resource.mjs",show (B.unpack (Core.coreBytes core)),T.unpack abi]
  when (run == Just "1") $ it "checks both directions of the JavaScript FFI in Node" $ do
    m <- B.readFile "test/golden/ffi.wat" >>= either (fail . show) checked . parseWatBytes
    decode (encode m) `shouldBe` Right (toModule m)
    parseWat (renderWat m) `shouldBe` Right (toModule m)
    core <- either (fail . show) pure (Core.fromBinary (encode m))
    abi <- either (fail . show) pure (JS.coreManifest core)
    JS.manifest m `shouldBe` Right abi
    callProcess "node" ["test/ffi.mjs",show (B.unpack (Core.coreBytes core)),T.unpack abi]
    browsers <- lookupEnv "WASM_BROWSERS"
    when (browsers == Just "1") $
      callProcess "node" ["test/browser.cjs",show (B.unpack (Core.coreBytes core)),T.unpack abi]
  case run of
    Just "1" -> it "executes both encodings in Node and compares with WABT" integration
    _ -> pure ()

-- Run one module per variant through the same independent interpreter.
-- Each export has a deterministic name so a mismatch identifies its inputs.
integerParity :: IO ()
integerParity = do
  let cases ty lit ops =
        [(ty,[lit a,lit b,op]) | a <- [minBound,-1,0,1,13,maxBound],
         b <- [minBound,-65,-33,-1,0,1,2,31,32,33,63,64,65,maxBound], op <- ops]
      trials = cases I32 I32Const [I32And,I32Or,I32Xor,I32Shl,I32ShrU,I32ShrS,I32Rotl,I32Rotr,
                                  I32Add,I32Mul,I32DivS,I32DivU] ++
               cases I64 I64Const [I64And,I64Or,I64Xor,I64Shl,I64ShrU,I64ShrS,I64Rotl,I64Rotr,
                                  I64Add,I64Mul,I64DivS,I64DivU]
      funcs = [Function (Signature [] (Just t)) [] ops | (t,ops) <- trials]
      exports = zipWith (\i _ -> Export (T.pack ("case" ++ show i)) (FuncIdx i)) [0..] funcs
      command = (Process.proc "wasm-interp" ["-","--run-all-exports"])
        { Process.std_in = Process.CreatePipe, Process.std_out = Process.CreatePipe }
      execute m = Process.withCreateProcess command $ \input output _ child -> do
        Just writer <- pure input
        Just reader <- pure output
        B.hPut writer (encode m)
        hClose writer
        results <- lines . T.unpack . UTF8.decodeUtf8 <$> B.hGetContents reader
        Process.waitForProcess child `shouldReturn` ExitSuccess
        length results `shouldBe` length trials
        pure results
  original <- checked (Module [] funcs exports)
  folded <- either (fail . show) pure (optimizeWith [FoldIntegers] original)
  expected <- execute original
  actual <- execute folded
  [ (ops,x,y) | ((_,ops),x,y) <- zip3 trials expected actual, x /= y ] `shouldBe` []

integration :: IO ()
integration = do
  let host = Import "host" "mix" (Signature [I32,I64] (Just I64))
      x = LocalIdx 0
      sumTo = Function (Signature [I32] (Just I32)) [I32]
        [Block Nothing [Loop Nothing
          [LocalGet x,I32Eqz,BrIf (LabelIdx 1),LocalGet local,LocalGet x,I32Add,LocalSet local,
           LocalGet x,I32Const 1,I32Sub,LocalSet x,Br (LabelIdx 0)]],LocalGet local]
      choice = Function (Signature [I32] (Just I32)) []
        [LocalGet x,If (Just I32) [I32Const 9] [I32Const 5]]
      scalar (op,_,name,args,r) = (name,Function (Signature args (Just r)) []
        (zipWith (\i _ -> LocalGet (LocalIdx i)) [0..] args ++ [op]))
      extras = [("sumTo",sumTo),("choose",choice),
                ("nan",Function (Signature [] (Just F32)) [] [F32Const 0xffc01234]),
                ("negZero",Function (Signature [] (Just F64)) [] [F64Const 0x8000000000000000]),
                ("switch",Function (Signature [] (Just I32)) []
                   [I32Const 99,I32Const 1,BrTable [LabelIdx 0] (LabelIdx 0)])] ++ map scalar operators
      local = LocalIdx 1
      mix = Function (Signature [I32] (Just I64)) [I32,I32,I64]
        [LocalGet (LocalIdx 0),LocalTee local,Drop,LocalGet local,I64Const (-65),Call (FuncIdx 0)]
      set = Function (Signature [] (Just I32)) [I32]
        [I32Const 42, LocalSet (LocalIdx 0), LocalGet (LocalIdx 0)]
      constants = [minBound,-8193,-8192,-65,-64,-1,0,63,64,8191,8192,maxBound]
      many = [exported (T.pack ("f" ++ show n)) [] (Const32 n) | n <- [0..149]]
      defs = [("mix",mix),("set",set), exported "λ\"\\\NUL" [] (Const32 minBound),
              exported "max" [] (Const32 maxBound),
              exported "arith" [I32] (Mul (Sub (Get32 (LocalIdx 0)) (Const32 2)) (Const32 7)),
              exported "big" [] (Add (Const64 maxBound) (Sub (Mul (Const64 3) (Const64 4)) (Const64 11))),
              ("last",Function (Signature [] (Just I32)) [] [Call (FuncIdx 157)])]
             ++ many ++ [exported (T.pack (show n)) [] (Const64 n) | n <- constants]
  m <- either (fail . show) pure (buildModule [host] (defs ++ extras))
  decode (encode m) `shouldBe` Right (toModule m)
  parseWat (renderWat m) `shouldBe` Right (toModule m)
  callProcess "node" ["test/runtime.mjs", T.unpack (renderWat m), show (B.unpack (encode m))]
  v <- checked resourceModule
  callProcess "node" ["test/runtime.mjs", T.unpack (renderWat v), show (B.unpack (encode v)), "resources"]
  gc <- gcExample
  callProcess "node" ["test/runtime.mjs",T.unpack (renderWat gc),show (B.unpack (encode gc)), "gc"]
  vec <- checked vectorModule
  callProcess "node" ["test/runtime.mjs",T.unpack (renderWat vec),show (B.unpack (encode vec)), "simd"]

resourceModule :: Module
resourceModule = ModuleWith res [] functions exports
  where
    sig = Signature [I32] (Just I32)
    g = GlobalIdx 0
    res = Resources [] (Just (Limits 1 (Just 2))) (Just (Limits 1 Nothing))
      [Global I32 True (I32Const 0)] (Just (FuncIdx 0)) [] [(0,[FuncIdx 1])] [(0,B.pack [255,0,1])]
    functions =
      [ Function (Signature [] Nothing) [] [I32Const 2,GlobalSet g]
      , Function sig [] [LocalGet (LocalIdx 0),GlobalGet g,I32Add]
      , Function (Signature [] (Just I32)) []
          [I32Const 4,I32Const 0, I32Const 3,MemoryCopy,I32Const 4,
           Access Load8U (MemArg 0 0),I32Const 0,CallIndirect sig]
      ] ++ map access [minBound..maxBound]
    access a = let (_,t,align) = accessInfo a
                   args = if a >= Store32 then [I32,t] else [I32]
                   r = if a >= Store32 then Nothing else Just t
               in Function (Signature args r) []
                    (zipWith (\i _ -> LocalGet (LocalIdx i)) [0..] args ++ [Access a (MemArg align 4)])
    exports = [Export "read" (FuncIdx 2),ExportMemory "mem",ExportGlobal "state" g,ExportTable "table"]

gcExample :: IO ValidatedModule
gcExample = B.readFile "test/golden/gc.wat" >>= either (fail . show) checked . parseWatBytes

vectorModule :: Module
vectorModule = ModuleWith (emptyResources {memory = Just (Limits 1 Nothing)}) []
  (demo : map generate (Map.toList V.byMnemonic)) [Export "lane" (FuncIdx 0)]
  where
    demo = Function (Signature [] (Just I32)) []
      [I32Const 21, Simd "i32x4.splat" Nothing [], I32Const 21, Simd "i32x4.splat" Nothing [],
       Simd "i32x4.add" Nothing [], Simd "i32x4.extract_lane" Nothing [3]]
    generate (name,op) =
      let ps = V.inputs op
          get = zipWith (\i _ -> LocalGet (LocalIdx i)) [0..] ps
          arg = (\a -> MemArg a 0) <$> V.alignment op
      in Function (Signature ps (V.output op)) [] (get ++ [Simd name arg (replicate (V.immediateCount op) 0)])
