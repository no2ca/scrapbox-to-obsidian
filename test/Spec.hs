module Main (main) where

import Cli (Args (..), Command (..), parseArgs)
import Control.Monad (unless)
import Data.ByteString.Char8 qualified as BC
import Data.Either (isLeft)
import Data.Text qualified as T
import Obsidian.FileName (findCollisions, pageFileName, sanitizeTitle)
import Obsidian.Render (Options (..), codeLanguage, convertPage)
import Scrapbox.Export (Export (..), Page (..), decodeExport, pageBody)
import Scrapbox.Url (encodeURIComponent, rootPathUrl)
import System.Exit (exitFailure)

-- | テスト名・実際の値・期待する値
data Case = forall a. (Eq a, Show a) => Case String a a

opts :: Options
opts = Options {projectName = "proj"}

-- | 1 ページ分 (タイトル行は自動で付ける) を変換する
conv :: [String] -> String
conv ls = convertPage opts ("title" : ls)

-- | 1 ページ分を変換した結果を比べる
convCase :: String -> [String] -> String -> Case
convCase name input = Case name (conv input)

icon :: String -> String -> String
icon src alt = "<img src='" ++ src ++ "' alt='" ++ alt ++ ".icon' height=\"19.5\"/>"

------------------------------------------------------------------------------

conversion :: [Case]
conversion =
  [ convCase "plain" ["hello"] "hello"
  , convCase "empty page" [] ""
  , convCase "internal link" ["see [foo bar] and [a/b]"] "see [[foo bar]] and [[a-b|a/b]]"
  , convCase "link to unsafe title" ["[x: y] [.git]"] "[[x： y|x: y]] [[＿git|.git]]"
  , convCase "root link" ["[/other/page]"] "[/other/page](https://scrapbox.io/other/page)"
  , convCase
      "root link with spaces"
      ["[/other/The Page]"]
      "[/other/The Page](https://scrapbox.io/other/The_Page)"
  , convCase
      "root link to non-ascii title"
      ["[/other/日本]"]
      "[/other/日本](https://scrapbox.io/other/%E6%97%A5%E6%9C%AC)"
  , convCase "url" ["go https://example.com now"] "go https://example.com now"
  , convCase "href first" ["[https://example.com Example Site]"] "[Example Site](https://example.com)"
  , convCase "content first" ["[Example https://example.com]"] "[Example](https://example.com)"
  , convCase "image" ["[https://i.gyazo.com/abc.png]"] "![image](https://i.gyazo.com/abc.png)"
  , convCase
      "gyazo"
      ["[https://gyazo.com/0123456789abcdef0123456789abcdef]"]
      "![image](https://gyazo.com/0123456789abcdef0123456789abcdef/thumb/1000)"
  , convCase "heading 1" ["[* small]"] "### small"
  , convCase "heading 2" ["[** mid]"] "## mid"
  , convCase "heading 3" ["[*** big]"] "# big"
  , convCase "bold in list" [" [* b]"] "- **b**"
  , convCase "strong" ["[[strong]] text"] "**strong** text"
  , convCase "italic strike" ["[/ i] [- s] [~ t]"] "*i* ~~s~~ ~~t~~"
  , convCase "marker" ["[+ m]"] "==m=="
  , convCase "decoration with link" ["[* a [link] b]"] "### a [[link]] b"
  , convCase "code" ["use `[not link]` here"] "use `[not link]` here"
  , convCase "code in decoration" ["[~ 答え: `virtual`]"] "~~答え: `virtual`~~"
  , convCase "decoration in code" ["`[* x]` and [* y]"] "`[* x]` and ### y"
  , convCase "url with brackets" ["https://a.jp/?s[t]=1&s[y]=2"] "https://a.jp/?s[t]=1&s[y]=2"
  , convCase "formula" ["[$ x^2 ]"] "$x^2$"
  , convCase "hashtag" ["#tag and #other"] "#tag and #other"
  , convCase "icon" ["[me.icon]"] (icon "https://scrapbox.io/api/pages/proj/me/icon" "me")
  , convCase "icon x2" ["[/p/me.icon*2]"] (concat (replicate 2 (icon "https://scrapbox.io/api/pages/p/me/icon" "/p/me")))
  , convCase
      "icon with unsafe name"
      ["[it's me.icon]"]
      (icon "https://scrapbox.io/api/pages/proj/it&#39;s_me/icon" "it&#39;s me")
  , convCase "icon count is capped" ["[me.icon*99999999999999999999999]"] (concat (replicate 100 (icon "https://scrapbox.io/api/pages/proj/me/icon" "me")))
  , convCase "hr" ["[/icons/hr.icon]"] "---"
  , convCase "quote" ["> quoted [link]"] "> quoted [[link]]"
  , convCase "helpfeel" ["? how to"] "`? how to`"
  , convCase "command" ["$ ls -la"] "`$ ls -la`"
  , convCase "nested list" ["top", " a", "  b", "\tc"] "top\n- a\n    - b\n- c"
  , convCase "number list" [" 1. one", " 2. two"] "1. one\n2. two"
  , convCase
      "code block"
      ["code:main.hs", " main = pure ()", "  -- indented", "after"]
      "main.hs\n\n```haskell\nmain = pure ()\n -- indented\n```\n\nafter"
  , convCase "empty code block" ["code:a.py", "after"] "a.py\n\n```python\n```\n\nafter"
  , convCase
      "code block containing a fence"
      ["code:README.md", " ```js", " x", " ```"]
      "README.md\n\n````markdown\n```js\nx\n```\n````\n"
  , convCase
      "table"
      ["table:t", " a\tb", " [x]\t1|2"]
      "t\n\n| a | b |\n| -- | -- |\n| [[x]] | 1\\|2 |\n"
  , convCase "ragged table" ["table:t", " a", " b\tc"] "t\n\n| a |  |\n| -- | -- |\n| b | c |\n"
  , convCase
      "google map"
      ["[N35.6,E139.7,Z14 東京]"]
      "[東京](https://www.google.com/maps/place/%E6%9D%B1%E4%BA%AC/@35.6,139.7,14z)"
  , -- 最後の "]" で装飾が閉じる (scrapbox-parser と同じ挙動)。指数爆発しないことの確認も兼ねる
    convCase "many brackets" ["[* " ++ concat (replicate 40 "[a]")] ("### " ++ concat (replicate 39 "[[a]]") ++ "[a")
  ]

fileNames :: [Case]
fileNames =
  [ Case "sanitize plain" (sanitizeTitle "ページ") "ページ"
  , Case "sanitize specials" (sanitizeTitle "a/b\\c:d*e?f\"g<h>i|j#k^l[m]") "a-b＼c：d＊e？f＂g＜h＞i｜j＃k＾l［m］"
  , Case "sanitize leading dot" (sanitizeTitle ".a.b") "＿a.b"
  , Case "sanitize empty" (sanitizeTitle "") "＿"
  , Case "page file name" (pageFileName "a/b") "a-b.md"
  , Case "no collisions" (findCollisions ["a", "b"]) []
  , Case
      "collisions"
      (findCollisions ["a/b", "x", "a-b", "X", "y"])
      [("a-b.md", ["a/b", "a-b"]), ("x.md", ["x", "X"])]
  ]

codeLanguages :: [Case]
codeLanguages =
  [ Case "lang from extension" (codeLanguage "main.hs") "haskell"
  , Case "lang upper case" (codeLanguage "Main.PY") "python"
  , Case "lang from name" (codeLanguage "js") "javascript"
  , Case "lang unknown extension" (codeLanguage "x.go") "go"
  , Case "lang with spaces" (codeLanguage "my notes") ""
  ]

urls :: [Case]
urls =
  [ Case "encode ascii" (encodeURIComponent "a b&c") "a%20b%26c"
  , Case "encode 4 bytes" (encodeURIComponent "😀") "%F0%9F%98%80"
  , Case "root url slash in title" (rootPathUrl "/p/a/b") "https://scrapbox.io/p/a%2Fb"
  , Case "root url project only" (rootPathUrl "/p") "https://scrapbox.io/p"
  ]

exports :: [Case]
exports =
  [ Case
      "plain export"
      (decodeExport (BC.pack "{\"name\":\"p\",\"pages\":[{\"title\":\"t\",\"lines\":[\"t\",\"x\"],\"updated\":5}]}"))
      (Right (Export (Just (txt "p")) [Page (txt "t") [txt "t", txt "x"] (Just 5)]))
  , Case
      "export with metadata"
      (exportPages <$> decodeExport (BC.pack "{\"pages\":[{\"title\":\"t\",\"lines\":[{\"text\":\"t\",\"id\":\"1\"},{\"text\":\"y\"}]}]}"))
      (Right [Page (txt "t") [txt "t", txt "y"] Nothing])
  , Case
      "page body"
      (pageBody (Page (txt "t") [txt "t", txt "a"] Nothing))
      [txt "a"]
  , Case "broken export" (isLeft (decodeExport (BC.pack "{\"pages\": 1}"))) True
  ]
  where
    txt = T.pack

cli :: [Case]
cli =
  [ Case "args input" (parseArgs ["a.json"]) (Right (Run (Args "a.json" Nothing "obsidianPages")))
  , Case "args project" (parseArgs ["a.json", "p"]) (Right (Run (Args "a.json" (Just "p") "obsidianPages")))
  , Case "args -o" (parseArgs ["-o", "out", "a.json"]) (Right (Run (Args "a.json" Nothing "out")))
  , Case "args -oDIR" (parseArgs ["a.json", "-oout"]) (Right (Run (Args "a.json" Nothing "out")))
  , Case "args --output=" (parseArgs ["--output=out", "a.json"]) (Right (Run (Args "a.json" Nothing "out")))
  , Case "args --" (parseArgs ["--", "-a.json"]) (Right (Run (Args "-a.json" Nothing "obsidianPages")))
  , Case "args help" (parseArgs ["a.json", "--help"]) (Right Help)
  , Case "args unknown option" (isLeft (parseArgs ["-x", "a.json"])) True
  , Case "args missing dir" (isLeft (parseArgs ["a.json", "-o"])) True
  , Case "args none" (isLeft (parseArgs [])) True
  , Case "args too many" (isLeft (parseArgs ["a", "b", "c"])) True
  ]

------------------------------------------------------------------------------

main :: IO ()
main = do
  let cases = concat [conversion, fileNames, codeLanguages, urls, exports, cli]
  failures <- fmap concat . mapM run $ cases
  putStrLn (show (length cases - length failures) ++ "/" ++ show (length cases) ++ " passed")
  unless (null failures) exitFailure
  where
    run (Case name actual expected)
      | actual == expected = pure []
      | otherwise = do
          putStrLn ("FAIL: " ++ name)
          putStrLn ("  expected: " ++ show expected)
          putStrLn ("  actual:   " ++ show actual)
          pure [name]
