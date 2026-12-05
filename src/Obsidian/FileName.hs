-- | ページタイトルから Obsidian のファイル名を作る。
module Obsidian.FileName
  ( sanitizeTitle
  , pageFileName
  , findCollisions
  ) where

import Data.Char (toLower)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)

-- | ファイル名・リンク先として使えるようにタイトルを変換する。
--
-- * @/@ はディレクトリ区切りになるので @-@ にする
-- * Obsidian がファイル名に使えない文字 (@\\ : * ? " < > |@) と、
--   リンク内で特別な意味を持つ文字 (@# ^ [ ]@) は全角文字にする
-- * 先頭の @.@ は隠しファイル扱いされるので @＿@ にする
-- * 空のタイトルは @＿@ にする
sanitizeTitle :: String -> String
sanitizeTitle title = case map replace title of
  [] -> "＿"
  '.' : rest -> '＿' : rest
  t -> t
  where
    replace c = fromMaybe c (lookup c table)
    table =
      [ ('/', '-'), ('\\', '＼'), (':', '：'), ('*', '＊'), ('?', '？')
      , ('"', '＂'), ('<', '＜'), ('>', '＞'), ('|', '｜')
      , ('#', '＃'), ('^', '＾'), ('[', '［'), (']', '］')
      ]

-- | ページタイトルからファイル名を作る
pageFileName :: String -> FilePath
pageFileName title = sanitizeTitle title ++ ".md"

-- | 変換後に同じファイルになってしまうタイトルの組を探す。
-- Windows や macOS のファイルシステムを考えて大文字小文字は区別しない。
-- 結果はファイル名順、各組のタイトルは元の順序のまま。
findCollisions :: [String] -> [(FilePath, [String])]
findCollisions titles =
  sortOn fst
    [(pageFileName t, ts) | ts@(t : _ : _) <- Map.elems groups]
  where
    groups =
      Map.map reverse $
        Map.fromListWith (++) [(map toLower (pageFileName t), [t]) | t <- titles]
