{-# LANGUAGE OverloadedStrings #-}
module Language.WebAssembly.Parser (parseWat, parseWatBytes, parseWatString, WatError (..), Node (..), parseTree, floatBits, parseModuleSyntax) where

import Control.Monad (unless, when)
import Data.Bits (shiftL)
import qualified Data.ByteString as B
import Data.Char (chr, digitToInt, isDigit)
import Data.List (stripPrefix)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as UTF8
import Data.Word (Word32)
import GHC.Float (castFloatToWord32, castDoubleToWord64)
import Language.WebAssembly.AST
import qualified Language.WebAssembly.SIMD as V
import Language.WebAssembly.Numeric (byName, accessInfo)
import Text.Parsec hiding (State, count, label, labels, tab)
import Text.Parsec.String (Parser)
import Text.Read (readMaybe)

data WatError = SyntaxError String | ResolveError String deriving (Eq, Show)
data Node = A String | Q B.ByteString | QuotedId B.ByteString | L [Node] deriving (Eq, Show)
type Result = Either String
type Names = M.Map String Word32

parseWatBytes :: B.ByteString -> Either WatError Module
parseWatBytes = either (const (Left (SyntaxError "invalid UTF-8"))) parseWat . UTF8.decodeUtf8'

parseWat :: Text -> Either WatError Module
parseWat = parseWatString . T.unpack

parseWatString :: String -> Either WatError Module
parseWatString input = parseModuleSyntax input >>= either (Left . ResolveError) Right . resolve

parseModuleSyntax :: String -> Either WatError Node
parseModuleSyntax input
  | length input > 4194304 = Left (SyntaxError "input exceeds 4M characters")
  | otherwise = case parse (spacesAndComments *> many (node 0) <* eof) "module.wat" input of
      Left err -> Left (SyntaxError (show err))
      Right [m@(L (A "module":_))] -> Right m
      Right fields -> Right (L (A "module":fields))

parseTree :: Text -> Either WatError Node
parseTree = parseSyntax . T.unpack

parseSyntax :: String -> Either WatError Node
parseSyntax input
  | length input > 4194304 = Left (SyntaxError "input exceeds 4M characters")
  | otherwise = case parse (spacesAndComments *> node 0 <* eof) "module.wat" input of
      Left err -> Left (SyntaxError (show err))
      Right tree -> Right tree

spacesAndComments :: Parser ()
spacesAndComments = skipMany (skipMany1 (oneOf " \t\n\r") <|> line <|> block <|> annotation)
  where
    annotation = do
      _ <- try (string "(@" <* notFollowedBy (try (string "custom" <* oneOf " \t\n\r")))
      _ <- many1 (satisfy (\c -> c>='!' && c<='~' && c `notElem` ("();\"" :: String)))
      spacesAndComments
      _ <- many (node 1)
      _ <- char ')'
      pure ()
    line = try (string ";;") >> skipMany (noneOf "\n\r")
    block = try (string "(;") >> manyTill (block <|> (anyChar >> pure ())) (try (string ";)")) >> pure ()

node :: Int -> Parser Node
node depth
  | depth > 256 = fail "nesting limit"
  | otherwise = (list <|> try (char '$' *> (QuotedId <$> literal)) <|> (Q <$> literal) <|> atom) <* spacesAndComments
  where
    list = L <$> between (char '(' *> spacesAndComments) (char ')') (many (node (depth+1)))
    atom = A <$> many1 (satisfy (\c -> c >= '!' && c <= '~' && c `notElem` ("();\"" :: String))) <* notFollowedBy (char '"')
    literal = B.concat <$> between (char '"') (char '"') (many byte)
    byte = (char '\\' *> escaped) <|> (UTF8.encodeUtf8 . T.singleton <$> noneOf "\\\"\r\n")
    escaped = (B.singleton . fromIntegral . fromEnum <$> choice
      [char 'n' >> pure '\n',char 'r' >> pure '\r',char 't' >> pure '\t',oneOf "\\\"'"])
      <|> do
        digits <- between (string "u{") (char '}') (many1 hexDigit)
        case readMaybe ("0x" ++ digits) :: Maybe Integer of
          Just n | n <= 0x10ffff && (n < 0xd800 || n > 0xdfff) ->
            pure (UTF8.encodeUtf8 (T.singleton (chr (fromInteger n))))
          _ -> fail "invalid Unicode scalar"
      <|> do
        h <- digitToInt <$> hexDigit
        l <- digitToInt <$> hexDigit
        pure (B.singleton (fromIntegral (16*h+l)))

name :: B.ByteString -> Result Text
name = either (const (Left "invalid UTF-8 name")) Right . UTF8.decodeUtf8'

nat :: String -> Result Word32
nat s = case readMaybe s :: Maybe Integer of
  Just n | n >= 0 && n <= 4294967295 -> Right (fromInteger n)
  _ -> Left ("bad index " ++ s)

index :: Names -> String -> Result Word32
index names s@('$':_) = maybe (Left ("unknown identifier " ++ s)) Right (M.lookup s names)
index _ s = nat s

identifier :: [Node] -> (Maybe String,[Node])
identifier (A s@('$':_:_):xs) = (Just s,xs)
identifier xs = (Nothing,xs)

bindings :: [Maybe String] -> Result Names
bindings ids = do
  let pairs = [(s,i) | (Just s,i) <- zip ids [0..]]
      env = M.fromList pairs
  unless (M.size env == length pairs) (Left "duplicate identifier")
  pure env

value :: Node -> Result ValueType
value (A "v128") = Right V128
value (A "i32") = Right I32
value (A "i64") = Right I64
value (A "f32") = Right F32
value (A "f64") = Right F64
value (A "externref") = Right ExternRef
value (A "funcref") = Right FuncRef
value (L [A "ref",A "null",A i]) = Ref Nullable . TypeIdx <$> nat i
value (L [A "ref",A i]) = Ref NonNull . TypeIdx <$> nat i
value x = Left ("invalid value type " ++ show x)

field :: [String] -> Node -> Bool
field tags (L (A tag:_)) = tag `elem` tags
field _ _ = False

declarations :: String -> [Node] -> Result [(Maybe String,ValueType)]
declarations tag ns = concat <$> mapM decl [xs | L (A k:xs) <- ns,k == tag]
  where
    decl xs = do
      let (key,ts) = identifier xs
      when (key /= Nothing && length ts /= 1) (Left "expected one named variable")
      mapM (\x -> (,) key <$> value x) ts

signature :: [Node] -> Result Signature
signature ns = do
  when (any (field ["param"]) (dropWhile (not . field ["result"]) ns) ||
        any (field ["param","result"]) (dropWhile (not . field ["local"]) ns))
    (Left "declarations out of order")
  ps <- declarations "param" ns
  rs <- declarations "result" ns
  unless (all ((== Nothing) . fst) rs) (Left "named result")
  pure (FunctionType (map snd ps) (map snd rs))

resolve :: Node -> Result Module
resolve (L (A "module":nodes)) = do
  let (_,fields) = identifier nodes
      is = [xs | L (A "import":xs) <- fields]
      fs = [xs | L (A "func":xs) <- fields]
      named = [fst (identifier xs) | [_,_,L (A "func":xs)] <- is] ++ map (fst . identifier) fs
      find tag = [xs | L (A k:xs) <- fields, k == tag]
  unless (all (field ["rec","import","func","table","memory","global","export","start","elem","data"]) fields)
    (Left "unsupported module field")
  when (any (field ["import"]) (dropWhile (not . field ["func","memory","global","table"]) fields)) (Left "import after function")
  env <- bindings named
  explicit <- case find "rec" of
    [] -> Right []
    [xs] -> mapM composite xs
    _ -> Left "multiple recursive groups"
  imports <- mapM (imp explicit) is
  defs <- mapM (function explicit env) (zip [fromIntegral (length is)..] fs)
  ex <- mapM (export env) (find "export")
  mem <- optionalOne limits (find "memory")
  tab <- optionalOne tableLimits (find "table")
  gs <- mapM global (find "global")
  entry <- optionalOne (startFunc env) (find "start")
  let isDecl (A "declare":_) = True
      isDecl _ = False
      elems = find "elem"
  decls <- concat <$> mapM (declaration env) (filter isDecl elems)
  es <- mapM (element env) (filter (not . isDecl) elems)
  ds <- mapM dat (find "data")
  let res = Resources explicit mem tab gs entry decls es ds
  pure (ModuleWith res imports (map fst defs) (concatMap snd defs ++ ex))
  where
    optionalOne _ [] = Right Nothing
    optionalOne f [x] = Just <$> f x
    optionalOne _ _ = Left "duplicate singleton field"
    limits [A lo] = Limits <$> nat lo <*> pure Nothing
    limits [A lo,A hi] = Limits <$> nat lo <*> (Just <$> nat hi)
    limits _ = Left "invalid limits"
    tableLimits xs = case reverse xs of
      A "funcref":ys -> limits (reverse ys)
      _ -> Left "expected funcref"
    composite (L [A "type",L (A "struct":xs)]) = Struct <$> mapM member xs
    composite (L [A "type",L [A "array",x]]) = Array <$> storage x
    composite (L [A "type",L (A "func":xs)]) = FuncType <$> signature xs
    composite _ = Left "unsupported composite type"
    member (L [A "field",x]) = storage x
    member _ = Left "expected field"
    storage (L [A "mut",x]) = Field <$> value x <*> pure True
    storage x = Field <$> value x <*> pure False
    imp explicit [Q m,Q n,L (A "func":xs)] = do
      let (_,ds) = identifier xs
      unless (all (field ["type","param","result"]) ds) (Left "bad function import")
      Import <$> name m <*> name n <*> signatureUse explicit ds
    imp _ _ = Left "bad import"
    export env [Q n,L [A "func",A i]] = Export <$> name n <*> (FuncIdx <$> index env i)
    export _ [Q n,L [A "memory",A "0"]] = ExportMemory <$> name n
    export _ [Q n,L [A "table",A "0"]] = ExportTable <$> name n
    export _ [Q n,L [A "global",A i]] = ExportGlobal <$> name n <*> (GlobalIdx <$> nat i)
    export _ _ = Left "bad export"
    startFunc env [A i] = FuncIdx <$> index env i
    startFunc _ _ = Left "invalid start"
    global [ty,L ops] = do
      let (t,mut) = case ty of
            L [A "mut",x] -> (x,True)
            _ -> (ty,False)
      initOps <- instructions M.empty M.empty ops
      case initOps of
        [op] -> Global <$> value t <*> pure mut <*> pure op
        _ -> Left "bad initializer"
    global _ = Left "invalid global"
    declaration env (A "declare":A "func":ns) = mapM (ref env) ns
    declaration _ _ = Left "bad declarative element"
    element env (L [A "i32.const",A off]:A "func":ns) =
      (,) <$> integer 32 off <*> mapM (ref env) ns
    element _ _ = Left "bad element"
    ref env (A s) = FuncIdx <$> index env s
    ref _ _ = Left "bad element index"
    dat [L [A "i32.const",A off],Q bytes] = (,) <$> integer 32 off <*> pure bytes
    dat _ = Left "bad data"
resolve _ = Left "expected (module ...)"

signatureUse :: [Composite] -> [Node] -> Result Signature
signatureUse types ds = do
  inferred <- signature ds
  case filter (field ["type"]) ds of
    [] -> pure inferred
    [L [_,A s]] -> do
      i <- nat s
      case drop (fromIntegral i) types of
        FuncType t:_ | t == inferred || not (any (field ["param","result"]) ds) -> pure t
        _ -> Left "invalid function type use"
    _ -> Left "invalid type annotation"

function :: [Composite] -> Names -> (Word32,[Node]) -> Result (Function,[Export])
function explicit env (i,ns) = do
  let (_,xs) = identifier ns
      (ds,ops) = span (field ["export","type","param","result","local"]) xs
  sig@(FunctionType params _) <- signatureUse explicit ds
  ps <- declarations "param" ds
  ls <- declarations "local" ds
  locals <- bindings (map fst ps ++ replicate (length params - length ps) Nothing ++ map fst ls)
  inline <- mapM inlineExport (filter (field ["export"]) ds)
  body <- instructions env locals ops
  pure (Function sig (map snd ls) body,inline)
  where
    inlineExport (L [_,Q n]) = Export <$> name n <*> pure (FuncIdx i)
    inlineExport _ = Left "invalid inline export"

integer :: Num a => Int -> String -> Result a
integer bits s = case readMaybe s :: Maybe Integer of
  Just x | x >= negate (shiftL 1 (bits-1)) && x < shiftL 1 bits -> Right (fromInteger x)
  _ -> Left ("invalid integer " ++ s)

floatBits :: Int -> String -> Result Integer
floatBits width raw
  | s == "inf" = pure (sign + infinity)
  | s == "nan" = pure (sign + infinity + shiftL 1 (mantissa-1))
  | Just hex <- stripPrefix "nan:0x" s = case readMaybe ("0x" ++ hex) of
      Just n | n > 0 && n < shiftL 1 mantissa -> pure (sign + infinity + n)
      _ -> Left "bad NaN payload"
  | otherwise = maybe (Left "bad float") Right $
      if width == 32 then toInteger . castFloatToWord32 <$> finite raw
                     else toInteger . castDoubleToWord64 <$> finite raw
  where
    finite str = do
      x <- readMaybe str
      if isInfinite x || isNaN x then Nothing else Just x
    (sign,s) = case raw of
      '-':xs -> (shiftL 1 (width-1),xs)
      _ -> (0,raw)
    mantissa = if width == 32 then 23 else 52
    infinity = shiftL 1 (width-1) - shiftL 1 mantissa

instructions :: Names -> Names -> [Node] -> Result [Instruction]
instructions funcs locals input = do
  (ops,rest) <- go [] input
  unless (null rest) (Left "unexpected control delimiter")
  pure ops
  where
    go :: [Maybe String] -> [Node] -> Result ([Instruction],[Node])
    go labels xs
      | length labels > 256 = Left "control nesting limit"
      | otherwise = case xs of
          [] -> pure ([],[])
          A k:_ | k == "end" || k == "else" -> pure ([],xs)
          A k:ns | k `elem` ["block","loop","if"] -> do
            let (key,after) = identifier ns
                (rs,body) = span (field ["param","result"]) after
            t <- anonymous rs
            (ops,rest) <- go (key:labels) body
            (alt,end) <- case rest of
              A "else":ys | k == "if" -> go (key:labels) ys
              _ -> pure ([],rest)
            case end of
              A "end":ys -> do
                let op = case k of
                      "block" -> BlockSig t ops
                      "loop" -> LoopSig t ops
                      _ -> IfSig t ops alt
                prepend [op] <$> go labels ys
              _ -> Left ("missing end for " ++ k)
          L (A k:args):ns | k == "block" || k == "loop" ->
            go labels (A k:args ++ [A "end"] ++ ns)
          L (A "if":args):ns -> do
            let (key,after) = identifier args
                (rs,body) = span (field ["param","result"]) after
                (cond,arms) = break (field ["then"]) body
            unless (all (\x -> case x of L _ -> True; _ -> False) cond) (Left "expected folded condition")
            branches <- case arms of
              [L (_:yes)] -> pure yes
              [L (_:yes),L (A "else":no)] -> pure (yes ++ [A "else"] ++ no)
              _ -> Left "malformed folded if"
            go labels (cond ++ [A "if"] ++ maybe [] (pure . A) key ++ rs ++ branches ++ [A "end"] ++ ns)
          L (A k:args):ns -> do
            (op,operands) <- one labels k args
            (prefix,rest) <- go labels operands
            unless (null rest) (Left "invalid folded operands")
            prepend (prefix ++ [op]) <$> go labels ns
          A k:args -> do
            (op,rest) <- one labels k args
            prepend [op] <$> go labels rest
          _ -> Left "expected instruction"
    anonymous ds = do
      ps <- declarations "param" ds
      unless (all ((==Nothing) . fst) ps) (Left "named parameter in instruction")
      signature ds
    prepend prefix (ops,rest) = (prefix ++ ops,rest)
    one labels k ns = case (k,ns) of
      ("array.new_fixed",A i:A n:rest) -> do
        op <- ArrayNewFixed <$> (TypeIdx <$> nat i) <*> nat n
        pure (op,rest)
      ("array.copy",A i:A j:rest) -> do
        op <- ArrayCopy <$> (TypeIdx <$> nat i) <*> (TypeIdx <$> nat j)
        pure (op,rest)
      ("struct.get",A i:A j:rest) -> do
        op <- StructGet <$> (TypeIdx <$> nat i) <*> nat j
        pure (op,rest)
      ("struct.set",A i:A j:rest) -> do
        op <- StructSet <$> (TypeIdx <$> nat i) <*> nat j
        pure (op,rest)
      ("call_indirect",_) -> do
        let (ds,rest) = span (field ["param","result"]) ns
        s <- anonymous ds
        pure (CallIndirect s,rest)
      ("br_table",_) -> do
        let (targets,rest) = span isIndex ns
        case reverse targets of
          A s:ts -> do
            ls <- mapM (\x -> case x of
                          A n -> labelIndex labels n
                          _ -> Left "bad label") (reverse ts)
            l <- labelIndex labels s
            pure (BrTable ls l,rest)
          _ -> Left "missing default target"
      _ | Just op <- M.lookup (T.pack k) simple -> pure (op,ns)
        | Just info <- M.lookup (T.pack k) V.byMnemonic -> do
            (arg,after) <- case V.alignment info of
              Nothing -> pure (Nothing,ns)
              Just natural -> do
                (off,more) <- optionNat "offset=" 0 ns
                (align,rest) <- optionNat "align=" (2^natural) more
                case lookup align [(2^n,n) | n <- [0..natural]] of
                  Just n -> pure (Just (MemArg n off),rest)
                  _ -> Left "bad vector alignment"
            imm <- case (k,after) of
              ("v128.const",A "i8x16":more) -> Right more
              ("v128.const",_) -> Left "expected i8x16 lanes"
              _ -> Right after
            let (bytes,rest) = splitAt (V.immediateCount info) imm
            unless (length bytes == V.immediateCount info) (Left "missing lanes")
            values <- mapM (\x -> case x of
                                A s -> integer 8 s
                                _ -> Left "bad lane") bytes
            pure (Simd (T.pack k) arg values,rest)
        | Just a <- M.lookup (T.pack k) accesses -> do
            let (_,_,natural) = accessInfo a
            (off,after) <- optionNat "offset=" 0 ns
            (align,rest) <- optionNat "align=" (2^natural) after
            case lookup align [(2^n,n) | n <- [0..natural]] of
              Just n -> pure (Access a (MemArg n off),rest)
              _ -> Left "invalid memory alignment"
      (_,A s:rest) -> do
        op <- case k of
          "ref.null" -> RefNull . TypeIdx <$> nat s
          "ref.func" -> RefFunc . FuncIdx <$> index funcs s
          "call_ref" -> CallRef . TypeIdx <$> nat s
          "return_call_ref" -> ReturnCallRef . TypeIdx <$> nat s
          "struct.new" -> StructNew . TypeIdx <$> nat s
          "struct.new_default" -> StructNewDefault . TypeIdx <$> nat s
          "array.new" -> ArrayNew . TypeIdx <$> nat s
          "array.new_default" -> ArrayNewDefault . TypeIdx <$> nat s
          "array.get" -> ArrayGet . TypeIdx <$> nat s
          "array.set" -> ArraySet . TypeIdx <$> nat s
          "local.get" -> LocalGet . LocalIdx <$> index locals s
          "local.set" -> LocalSet . LocalIdx <$> index locals s
          "local.tee" -> LocalTee . LocalIdx <$> index locals s
          "global.get" -> GlobalGet . GlobalIdx <$> nat s
          "global.set" -> GlobalSet . GlobalIdx <$> nat s
          "call" -> Call . FuncIdx <$> index funcs s
          "return_call" -> ReturnCall . FuncIdx <$> index funcs s
          "br" -> Br <$> labelIndex labels s
          "br_if" -> BrIf <$> labelIndex labels s
          "i32.const" -> I32Const <$> integer 32 s
          "i64.const" -> I64Const <$> integer 64 s
          "f32.const" -> F32Const . fromInteger <$> floatBits 32 s
          "f64.const" -> F64Const . fromInteger <$> floatBits 64 s
          _ -> Left ("unknown instruction " ++ k)
        pure (op,rest)
      _ -> Left ("unknown instruction or missing argument: " ++ k)
    labelIndex labels s = LabelIdx <$> index (M.fromList [(key,i) | (Just key,i) <- reverse (zip labels [0..])]) s
    isIndex (A (c:_)) = c == '$' || isDigit c
    isIndex _ = False
    optionNat key _ (A s:rest) | Just x <- stripPrefix key s = do
      n <- nat x
      pure (n,rest)
    optionNat _ fallback ns = pure (fallback,ns)
    accesses = M.fromList [(k,a) | a <- [minBound..maxBound],let (k,_,_) = accessInfo a]
    simple = M.union byName (M.fromList
      [("array.len",ArrayLen),("ref.is_null",RefIsNull),("ref.as_non_null",RefAsNonNull),
       ("nop",Nop),("unreachable",Unreachable),("drop",Drop),("return",Return),("select",Select),
       ("memory.size",MemorySize),("memory.grow",MemoryGrow),("memory.copy",MemoryCopy),("memory.fill",MemoryFill)])
