module Main (main) where

import Control.Monad (unless)
import Data.IORef
import Obsidian.Render (Options (..), convertPage)
import System.Exit (exitFailure)

opts :: Options
opts = Options {projectName = "proj"}

-- | 1 ページ分 (タイトル行は自動で付ける) を変換する
conv :: [String] -> String
conv ls = convertPage opts ("title" : ls)

cases :: [(String, [String], String)]
cases =
  [ ("plain", ["hello"], "hello")
  , ("internal link", ["see [foo bar] and [a/b]"], "see [[foo bar]] and [[a-b|a/b]]")
  , ("link to unsafe title", ["[x: y] [.git]"], "[[x： y|x: y]] [[＿git|.git]]")
  , ("root link", ["[/other/page]"], "[/other/page](https://scrapbox.io/other/page)")
  , ("url", ["go https://example.com now"], "go https://example.com now")
  , ("href first", ["[https://example.com Example Site]"], "[Example Site](https://example.com)")
  , ("content first", ["[Example https://example.com]"], "[Example](https://example.com)")
  , ("image", ["[https://i.gyazo.com/abc.png]"], "![image](https://i.gyazo.com/abc.png)")
  , ( "gyazo"
    , ["[https://gyazo.com/0123456789abcdef0123456789abcdef]"]
    , "![image](https://gyazo.com/0123456789abcdef0123456789abcdef/thumb/1000)"
    )
  , ("heading 1", ["[* small]"], "### small")
  , ("heading 3", ["[*** big]"], "# big")
  , ("bold in list", [" [* b]"], "- **b**")
  , ("strong", ["[[strong]] text"], "**strong** text")
  , ("italic strike", ["[/ i] [- s] [~ t]"], "*i* ~~s~~ ~~t~~")
  , ("decoration with link", ["[* a [link] b]"], "### a [[link]] b")
  , ("code", ["use `[not link]` here"], "use `[not link]` here")
  , ("code in decoration", ["[~ 答え: `virtual`]"], "~~答え: `virtual`~~")
  , ("decoration in code", ["`[* x]` and [* y]"], "`[* x]` and ### y")
  , ("url with brackets", ["https://a.jp/?s[t]=1&s[y]=2"], "https://a.jp/?s[t]=1&s[y]=2")
  , ("formula", ["[$ x^2 ]"], "$x^2$")
  , ("hashtag", ["#tag and #other"], "#tag and #other")
  , ("icon", ["[me.icon]"], "<img src='https://scrapbox.io/api/pages/proj/me/icon' alt='me.icon' height=\"19.5\"/>")
  , ("icon x2", ["[/p/me.icon*2]"], concat (replicate 2 "<img src='https://scrapbox.io/api/pages/p/me/icon' alt='/p/me.icon' height=\"19.5\"/>"))
  , ("hr", ["[/icons/hr.icon]"], "---")
  , ("quote", ["> quoted [link]"], "> quoted [[link]]")
  , ("helpfeel", ["? how to"], "`? how to`")
  , ("command", ["$ ls -la"], "`$ ls -la`")
  , ("nested list", ["top", " a", "  b", "\tc"], "top\n- a\n    - b\n- c")
  , ("number list", [" 1. one", " 2. two"], "1. one\n2. two")
  , ( "code block"
    , ["code:main.hs", " main = pure ()", "  -- indented", "after"]
    , "main.hs\n\n```haskell\nmain = pure ()\n -- indented\n```\n\nafter"
    )
  , ( "table"
    , ["table:t", " a\tb", " [x]\t1|2"]
    , "t\n\n| a | b |\n| -- | -- |\n| [[x]] | 1\\|2 |\n"
    )
  , ("google map", ["[N35.6,E139.7,Z14 東京]"], "[東京](https://www.google.com/maps/place/%E6%9D%B1%E4%BA%AC/@35.6,139.7,14z)")
  , -- 最後の "]" で装飾が閉じる (scrapbox-parser と同じ挙動)。指数爆発しないことの確認も兼ねる
    ("many brackets", ["[* " ++ concat (replicate 40 "[a]")], "### " ++ concat (replicate 39 "[[a]]") ++ "[a")
  ]

main :: IO ()
main = do
  failures <- newIORef (0 :: Int)
  mapM_
    ( \(name, input, expected) -> do
        let actual = conv input
        unless (actual == expected) $ do
          modifyIORef failures (+ 1)
          putStrLn ("FAIL: " ++ name)
          putStrLn ("  expected: " ++ show expected)
          putStrLn ("  actual:   " ++ show actual)
    )
    cases
  n <- readIORef failures
  putStrLn (show (length cases - n) ++ "/" ++ show (length cases) ++ " passed")
  unless (n == 0) exitFailure
