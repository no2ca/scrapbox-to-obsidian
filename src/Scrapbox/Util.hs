-- | 文字列操作の小物 (ライブラリ内部用)
module Scrapbox.Util
  ( trim
  , splitOn
  ) where

import Data.Char (isSpace)
import Data.List (dropWhileEnd)

-- | 前後の空白を取り除く
trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

-- | 区切り文字で分割する。区切り文字が連続すれば空文字列が入る
splitOn :: Char -> String -> [String]
splitOn sep s = case break (== sep) s of
  (a, []) -> [a]
  (a, _ : rest) -> a : splitOn sep rest
