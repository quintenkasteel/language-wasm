module Main where

import Control.Monad (unless)
import qualified Data.ByteString as B
import qualified Data.Text.Encoding as UTF8
import Language.WebAssembly.Core
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.FilePath (takeDirectory, takeFileName, (</>))

main :: IO ()
main = do
  args <- getArgs
  (cases, output) <- case args of
    [file, dir] -> do
      cases <- lines <$> readFile file
      pure (cases, dir)
    _ -> fail "expected a manifest from scripts/spec.py"
  unless (length cases == 7132) (fail "incomplete manifest")
  counts <- mapM (check output) cases
  let valid = length (filter id counts)
  unless (valid == 2483) (fail "incomplete valid corpus")
  putStrLn
    ( "Native AST: "
        ++ show valid
        ++ " modules round-tripped, "
        ++ show (length cases - valid)
        ++ " invalid cases rejected"
    )

check :: FilePath -> String -> IO Bool
check output line = case words line of
  [kind, fmt, path] -> do
    b <- B.readFile path
    result <- case fmt of
      "binary" -> pure (fromBinary b)
      "text" -> assembleBytes Wasm3 b
      _ -> fail ("unknown format " ++ fmt)
    case (kind, result) of
      ("invalid", Left _) -> pure False
      ("valid", Right m) -> do
        let folder = output </> takeFileName (takeDirectory path)
            bytes = coreBytes m
        unless (fromBinary bytes == Right m) (fail ("native round trip: " ++ line))
        wat <- either (fail . show) pure (toWat m)
        unless ((fromWat wat >>= toWat) == Right wat) (fail ("native WAT round trip: " ++ line))
        createDirectoryIfMissing True folder
        let file = folder </> takeFileName path
        B.writeFile (if fmt == "binary" then file else file ++ ".wasm") bytes
        B.writeFile (file ++ ".wat") (UTF8.encodeUtf8 wat)
        pure True
      _ -> fail ("validation mismatch: " ++ line ++ show (fmap (const ()) result))
  _ -> fail ("invalid manifest line: " ++ line)
