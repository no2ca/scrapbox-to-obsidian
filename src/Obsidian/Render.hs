-- | Scrapbox の構文木を Obsidian 向けの Markdown に変換する。
-- blu3mo/ScrapboxToObsidian の convert.js を移植したもの。
module Obsidian.Render
  ( Options (..)
  , defaultOptions
  , convertPage
  , renderBlock
  , renderNode
  , pageFileName
  , sanitizeTitle
  ) where

import Data.Char (isAlphaNum, isAscii, isSpace, toLower)
import Data.List (dropWhileEnd, intercalate)
import Data.Maybe (fromMaybe)
import Scrapbox.Parser (parsePage)
import Scrapbox.Types

newtype Options = Options
  { projectName :: String -- ^ アイコン画像の取得元プロジェクト
  }

defaultOptions :: Options
defaultOptions = Options {projectName = "PROJECT_NAME"}

-- | ページの全行 (先頭はタイトル) を Markdown にする
convertPage :: Options -> [String] -> String
convertPage opts ls =
  intercalate "\n" [renderBlock opts 0 b | b <- parsePage ls, not (isTitle b)]
  where
    isTitle (Title _) = True
    isTitle _ = False

-- | ページタイトルからファイル名を作る
pageFileName :: String -> String
pageFileName title = sanitizeTitle title ++ ".md"

-- | ファイル名・リンク先として使えるようにタイトルを変換する。
--
-- * @/@ はディレクトリ区切りになるので @-@ にする
-- * Obsidian がファイル名に使えない文字 (@\\ : * ? " < > |@) と、
--   リンク内で特別な意味を持つ文字 (@# ^ [ ]@) は全角文字にする
-- * 先頭の @.@ は隠しファイル扱いされるので @＿@ にする
sanitizeTitle :: String -> String
sanitizeTitle title = case map replace title of
  '.' : rest -> '＿' : rest
  t -> t
  where
    replace c = fromMaybe c (lookup c table)
    table =
      [ ('/', '-'), ('\\', '＼'), (':', '：'), ('*', '＊'), ('?', '？')
      , ('"', '＂'), ('<', '＜'), ('>', '＞'), ('|', '｜')
      , ('#', '＃'), ('^', '＾'), ('[', '［'), (']', '］')
      ]

------------------------------------------------------------------------------
-- ブロック

renderBlock :: Options -> Int -> Block -> String
renderBlock _ _ (Title _) = ""
renderBlock _ _ (CodeBlock _ name content) =
  intercalate "\n" [name, "\n```" ++ fileType name, content, "```\n"]
renderBlock opts _ (Table _ name rows) =
  intercalate "\n" (name : "" : concat (zipWith row [0 :: Int ..] rows)) ++ "\n"
  where
    maxCol = maximum (1 : map length rows)
    row i cells =
      ("| " ++ intercalate " | " (map cell (pad cells)) ++ " |")
        : ["|" ++ concat (replicate maxCol " -- |") | i == 0]
    pad cells = cells ++ replicate (maxCol - length cells) []
    cell = escapePipe . concatMap (renderNode opts False)
    escapePipe = concatMap (\c -> if c == '|' then "\\|" else [c])
renderBlock opts top (Line indent nodes)
  | null content = ""
  | indent == top = content
  | otherwise = replicate (4 * (indent - top - 1)) ' ' ++ bullet ++ content
  where
    content = trim (concatMap (renderNode opts (indent == top)) nodes)
    bullet = if isNumbered content then "" else "- "
    isNumbered s = case span (`elem` ['0' .. '9']) s of
      (_ : _, '.' : ' ' : _) -> True
      _ -> False

------------------------------------------------------------------------------
-- ノード

-- | 第 2 引数はトップレベルの行かどうか (見出しへの変換に使う)
renderNode :: Options -> Bool -> Node -> String
renderNode opts section node = case node of
  Quote ns -> "> " ++ dropWhile isSpace (children ns)
  Helpfeel t -> "`? " ++ t ++ "`"
  Image {imageSrc = src} -> "![image](" ++ src ++ ")"
  Icon path pathType _
    | path `elem` ["/icons/hr", "/scrapboxlab/hr", "hr", "-"] -> "---"
    | pathType == Root -> iconTag ("https://scrapbox.io/api/pages" ++ path ++ "/icon") path
    | otherwise -> iconTag ("https://scrapbox.io/api/pages/" ++ projectName opts ++ "/" ++ path ++ "/icon") path
  Strong ns -> "**" ++ children ns ++ "**"
  Formula f -> "$" ++ f ++ "$"
  Decoration decos ns -> renderDecoration decos (children ns)
  Code t -> "`" ++ t ++ "`"
  CommandLine sym t -> "`" ++ [sym] ++ " " ++ t ++ "`"
  Link Root href _ -> "[" ++ href ++ "](https://scrapbox.io" ++ href ++ ")"
  Link Relative href _
    | sanitizeTitle href == href -> "[[" ++ href ++ "]]"
    | otherwise -> "[[" ++ sanitizeTitle href ++ "|" ++ href ++ "]]"
  Link Absolute href content
    -- URL だけならそのまま置けば Obsidian がリンクにする。
    -- [url](url) にすると URL 中の [ ] で壊れることがある
    | null content -> href
    | otherwise -> "[" ++ content ++ "](" ++ href ++ ")"
  GoogleMap place url -> "[" ++ place ++ "](" ++ url ++ ")"
  HashTag tag -> "#" ++ tag
  Blank t -> t
  Plain t -> t
  NumberList n ns -> n ++ ". " ++ children ns
  where
    children = concatMap (renderNode opts False)
    iconTag src path =
      "<img src='" ++ src ++ "' alt='" ++ path ++ ".icon' height=\"19.5\"/>"
    renderDecoration decos text =
      let has c = DecoChar c `elem` decos
          boldLevel = maximum (0 : [n | Bold n <- decos])
          italic = if has '/' then "*" ++ text ++ "*" else text
          strike = if has '~' || has '-' then "~~" ++ italic ++ "~~" else italic
          mark = if has '+' then "==" ++ strike ++ "==" else strike
       in case boldLevel of
            0 -> mark
            n
              | not section -> "**" ++ mark ++ "**"
              | n == 1 -> "### " ++ mark ++ "\n"
              | n == 2 -> "## " ++ mark ++ "\n"
              | otherwise -> "# " ++ mark ++ "\n"

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

------------------------------------------------------------------------------
-- コードブロックの言語

-- | ファイル名の拡張子からコードブロックの言語名を決める
fileType :: String -> String
fileType name
  | null ext || not (all isWord ext) = ""
  | otherwise = fromMaybe (map toLower ext) (lookup (map toLower ext) table)
  where
    ext = case break (== '.') (reverse name) of
      (rext, '.' : _) | not (null rext), all isWord rext -> reverse rext
      _ -> name
    isWord c = isAscii c && (isAlphaNum c || c == '_')
    table =
      [ (e, lang)
      | (exts, lang) <-
          [ (["javascript", "js"], "javascript")
          , (["typescript", "ts"], "typescript")
          , (["cpp", "hpp"], "cpp")
          , (["c", "cc", "h"], "c")
          , (["cs", "csharp"], "cs")
          , (["markdown", "md"], "markdown")
          , (["htm", "html"], "html")
          , (["json"], "json")
          , (["xml"], "xml")
          , (["yaml", "yml"], "yaml")
          , (["toml"], "toml")
          , (["ini"], "ini")
          , (["tex", "sty"], "tex")
          , (["svg"], "svg")
          , (["py", "python"], "python")
          , (["hs", "haskell"], "haskell")
          , (["rs", "rust"], "rust")
          , (["sh", "bash"], "bash")
          ]
      , e <- exts
      ]
