module Main where

import Control.Monad (unless, when)
import qualified Data.ByteString as B
import Data.Either (isRight)
import Language.WebAssembly
import Language.WebAssembly.Core
import qualified Language.WebAssembly.Syntax as Syntax
import System.Environment (getArgs)
import System.FilePath ((</>),takeFileName,takeDirectory)
import System.Directory (createDirectoryIfMissing)

main :: IO ()
main = do
  args <- getArgs
  (cases,output) <- case args of
    [file,dir] -> do
      cases <- lines <$> readFile file
      pure (cases,dir)
    _ -> fail "expected a manifest from scripts/spec.py"
  unless (length cases == 7132) (fail "incomplete manifest")
  counts <- mapM (check output) cases
  let valid = length (filter fst counts)
      native = length (filter snd counts)
  putStrLn ("Core 3.0 validation: " ++ show (length cases) ++ " cases, " ++ show valid ++ " valid")
  putStrLn ("Native AST: " ++ show native ++ " valid modules round-tripped, zero invalid accepted")
  when (native < 1414) (fail "native coverage regression")

check :: FilePath -> String -> IO (Bool,Bool)
check output line = case words line of
  [kind,fmt,path] -> do
    b <- B.readFile path
    let good = kind == "valid"
        binary = fmt == "binary"
        parseNative = if binary then either (const Nothing) Just (decode b)
                      else either (const Nothing) Just (parseWatBytes b)
        native = parseNative >>= either (const Nothing) Just . validate
    result <- if binary then checkBinary Wasm3 b else assembleBytes Wasm3 b
    let folder = output </> takeFileName (takeDirectory path)
        emit bytes = do
          createDirectoryIfMissing True folder
          B.writeFile (folder </> takeFileName path) bytes
    case result of
      Left (ToolFailure err) -> fail err
      Right m -> do
        when (binary && coreBytes m /= b) (fail ("binary changed: " ++ line))
        _ <- either (fail . show) pure (sections m)
        rebuilt <- Syntax.edit id m
        case rebuilt of
          Left e -> fail ("syntax round trip: " ++ line ++ show e)
          Right out -> emit (coreBytes out)
        pure ()
      _ -> pure ()
    unless (isRight result == good) (fail ("reference mismatch: " ++ line ++ show (fmap (const ()) result)))
    case native of
      Nothing -> pure (good,False)
      Just v -> do
        unless good (fail ("native false positive: " ++ line))
        let m = toModule v
        unless (decode (encode v) == Right m && parseWat (renderWat v) == Right m)
          (fail ("native round trip: " ++ line))
        verified <- verifyNative Wasm3 v
        unless (isRight verified) (fail ("native emission: " ++ line ++ show verified))
        emit (encode v)
        pure (good,True)
  _ -> fail ("invalid manifest line: " ++ line)
