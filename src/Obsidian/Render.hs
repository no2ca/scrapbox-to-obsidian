-- | Scrapbox の構文木を Obsidian 向けの Markdown に変換する。
-- blu3mo/ScrapboxToObsidian の convert.js を移植したもの。
module Obsidian.Render
  ( Options (..)
  , defaultOptions
  , convertPage
  , renderBlock
  , renderNode
  , codeLanguage
  ) where

import Data.Char (isAlphaNum, isAscii, isSpace, toLower)
import Data.List (group, intercalate)
import Data.Maybe (fromMaybe)
import Obsidian.FileName (sanitizeTitle)
import Scrapbox.Parser (parsePage)
import Scrapbox.Types
import Scrapbox.Url (iconUrl, rootIconUrl, rootPathUrl)
import Scrapbox.Util (trim)

newtype Options = Options
  { projectName :: String -- ^ アイコン画像の取得元プロジェクト
  }

defaultOptions :: Options
defaultOptions = Options {projectName = "PROJECT_NAME"}

-- | ページの全行 (先頭はタイトル) を Markdown にする
convertPage :: Options -> [String] -> String
convertPage opts ls =
  intercalate "\n" [renderBlock opts b | b <- parsePage ls, not (isTitle b)]
  where
    isTitle (Title _) = True
    isTitle _ = False

------------------------------------------------------------------------------
-- ブロック

renderBlock :: Options -> Block -> String
renderBlock _ (Title _) = ""
renderBlock _ (CodeBlock _ name content) =
  intercalate "\n" ([name, "", fence ++ codeLanguage name] ++ [content | not (null content)] ++ [fence, ""])
  where
    -- 中身に ``` があっても閉じないよう、中身より長いフェンスを使う
    fence = replicate (max 3 (longestRun '`' content + 1)) '`'
renderBlock opts (Table _ name rows) =
  intercalate "\n" (name : "" : concat (zipWith row [0 :: Int ..] rows)) ++ "\n"
  where
    maxCol = maximum (1 : map length rows)
    row i cells =
      ("| " ++ intercalate " | " (map cell (pad cells)) ++ " |")
        : ["|" ++ concat (replicate maxCol " -- |") | i == 0]
    pad cells = cells ++ replicate (maxCol - length cells) []
    cell = escapePipe . concatMap (renderNode opts False)
    escapePipe = concatMap (\c -> if c == '|' then "\\|" else [c])
renderBlock opts (Line indent nodes)
  | null content = ""
  | indent == 0 = content
  | otherwise = replicate (4 * (indent - 1)) ' ' ++ bullet ++ content
  where
    content = trim (concatMap (renderNode opts (indent == 0)) nodes)
    bullet = if isNumbered content then "" else "- "
    isNumbered s = case span (`elem` ['0' .. '9']) s of
      (_ : _, '.' : ' ' : _) -> True
      _ -> False

-- | 文字 c が連続する最大の長さ
longestRun :: Char -> String -> Int
longestRun c s = maximum (0 : [length g | g@(x : _) <- group s, x == c])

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
    | pathType == Root -> iconTag (rootIconUrl path) path
    | otherwise -> iconTag (iconUrl (projectName opts) path) path
  Strong ns -> "**" ++ children ns ++ "**"
  Formula f -> "$" ++ f ++ "$"
  Decoration decos ns -> renderDecoration decos (children ns)
  Code t -> "`" ++ t ++ "`"
  CommandLine sym t -> "`" ++ [sym] ++ " " ++ t ++ "`"
  Link Root href _ -> "[" ++ href ++ "](" ++ rootPathUrl href ++ ")"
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
      "<img src='" ++ escapeAttr src ++ "' alt='" ++ escapeAttr path ++ ".icon' height=\"19.5\"/>"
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

-- | HTML の属性値 (' で囲む) に入れられるようにする
escapeAttr :: String -> String
escapeAttr = concatMap esc
  where
    esc '&' = "&amp;"
    esc '\'' = "&#39;"
    esc '<' = "&lt;"
    esc '>' = "&gt;"
    esc c = [c]

------------------------------------------------------------------------------
-- コードブロックの言語

-- | ファイル名の拡張子からコードブロックの言語名を決める
codeLanguage :: String -> String
codeLanguage name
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
