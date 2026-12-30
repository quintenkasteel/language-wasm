{-# LANGUAGE OverloadedStrings #-}

module Language.WebAssembly.Core.Tree (renderTree) where

import qualified Data.ByteString as B
import Data.Char (isControl, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import Language.WebAssembly.Parser (Node (..))
import Numeric (showHex)

renderTree :: Node -> Either String Text
renderTree (A s)
  | null s || any unsafe s = Left ("invalid WAT atom")
  | otherwise = Right (T.pack s)
  where
    unsafe c = isControl c || isSpace c || c `elem` ("();\"" :: String)
renderTree (QuotedId bs) = ("$" <>) <$> renderTree (Q bs)
renderTree (Q bs) = Right ("\"" <> T.concat (map escape (B.unpack bs)) <> "\"")
  where
    escape b
      | b >= 32 && b <= 126 && b /= 34 && b /= 92 = T.singleton (toEnum (fromIntegral b))
      | otherwise = "\\" <> T.justifyRight 2 '0' (T.pack (showHex b ""))
renderTree (L xs) = do
  children <- traverse renderTree xs
  pure ("(" <> T.unwords children <> ")")
