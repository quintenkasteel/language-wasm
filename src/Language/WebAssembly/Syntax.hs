{-# LANGUAGE OverloadedStrings #-}
-- | Generic WAT syntax, including constructs without a dedicated typed
-- constructor. Use 'assembleTree' after editing. Whitespace, comments and
-- spelling of string escapes are not preserved. Binary encoding normalizes LEBs.
module Language.WebAssembly.Syntax
  ( Node (..), parseTree, renderTree, form, string, rewriteTree
  , inspect, assembleTree, edit
  ) where

import qualified Language.WebAssembly.Core.Tree as Tree
import Data.Text (Text)
import qualified Data.Text.Encoding as UTF8
import Language.WebAssembly.Core
import Language.WebAssembly.Parser (Node (..), parseTree)

form :: String -> [Node] -> Node
form key xs = L (A key:xs)

string :: Text -> Node
string = Q . UTF8.encodeUtf8

rewriteTree :: (Node -> Node) -> Node -> Node
rewriteTree f (L xs) = f (L (map (rewriteTree f) xs))
rewriteTree f x = f x

renderTree :: Node -> Either CoreError Text
renderTree = either (Left . Rejected) Right . Tree.renderTree

inspect :: CoreModule -> IO (Either CoreError Node)
inspect m = do
  text <- disassemble m
  pure (text >>= either (Left . Rejected . show) Right . parseTree)

assembleTree :: Profile -> Node -> IO (Either CoreError CoreModule)
assembleTree p = either (pure . Left) (assemble p) . renderTree

edit :: (Node -> Node) -> CoreModule -> IO (Either CoreError CoreModule)
edit f m = inspect m >>= either (pure . Left) (assembleTree (coreProfile m) . f)
