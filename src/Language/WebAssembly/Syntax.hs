{-# LANGUAGE OverloadedStrings #-}
-- | Generic WAT syntax, including constructs without a dedicated typed
-- constructor. Use 'assembleTree' after editing. Whitespace, comments and
-- spelling of string escapes are not preserved. For byte fidelity use Core.
module Language.WebAssembly.Syntax
  ( Node (..), parseTree, renderTree, form, string, rewriteTree
  , inspect, assembleTree, edit
  ) where

import qualified Data.ByteString as B
import Data.Char (isSpace, isControl)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as UTF8
import Language.WebAssembly.Core
import Language.WebAssembly.Parser (Node (..), parseTree)
import Numeric (showHex)

form :: String -> [Node] -> Node
form key xs = L (A key:xs)

string :: Text -> Node
string = Q . UTF8.encodeUtf8

rewriteTree :: (Node -> Node) -> Node -> Node
rewriteTree f (L xs) = f (L (map (rewriteTree f) xs))
rewriteTree f x = f x

renderTree :: Node -> Either CoreError Text
renderTree (A s)
  | null s || any unsafe s = Left (Rejected "invalid WAT atom")
  | otherwise = Right (T.pack s)
  where unsafe c = isControl c || isSpace c || c `elem` ("();\"" :: String)
renderTree (QuotedId bs) = ("$" <>) <$> renderTree (Q bs)
renderTree (Q bs) = Right ("\"" <> T.concat (map escape (B.unpack bs)) <> "\"")
  where
    escape b
      | b >= 32 && b <= 126 && b /= 34 && b /= 92 = T.singleton (toEnum (fromIntegral b))
      | otherwise = "\\" <> T.justifyRight 2 '0' (T.pack (showHex b ""))
renderTree (L xs) = do
  children <- traverse renderTree xs
  pure ("(" <> T.unwords children <> ")")

inspect :: CoreModule -> IO (Either CoreError Node)
inspect m = do
  text <- disassemble m
  pure (text >>= either (Left . Rejected . show) Right . parseTree)

assembleTree :: Profile -> Node -> IO (Either CoreError CoreModule)
assembleTree p = either (pure . Left) (assemble p) . renderTree

edit :: (Node -> Node) -> CoreModule -> IO (Either CoreError CoreModule)
edit f m = inspect m >>= either (pure . Left) (assembleTree (coreProfile m) . f)
