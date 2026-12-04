-- | Scrapbox 記法のパーサー。
--
-- @\@progfay/scrapbox-parser@ (v8) と同じ方針で動く:
-- ノードの種類ごとに優先順位があり、優先度の高いパターンが文字列中の
-- どこかにマッチしたら、そこで左・ノード・右に分割して左右を再帰的に解析する。
module Scrapbox.Parser
  ( parsePage
  , parseBlocks
  , parseLine
  , parseInline
  , Ctx (..)
  , topCtx
  , indentOf
  ) where

import Data.Bits (shiftR, (.&.), (.|.))
import Data.Char (isAlphaNum, isAscii, isDigit, isSpace, ord, toUpper)
import Data.List (intercalate, isPrefixOf, isSuffixOf, nub, stripPrefix)
import Data.Maybe (listToMaybe, mapMaybe)
import Numeric (showHex)
import Scrapbox.Matcher
import Scrapbox.Types

------------------------------------------------------------------------------
-- ブロック

-- | ページの全行をブロック列にする。先頭行はタイトル。
parsePage :: [String] -> [Block]
parsePage [] = []
parsePage (t : ls) = Title t : parseBlocks ls

parseBlocks :: [String] -> [Block]
parseBlocks [] = []
parseBlocks (l : ls)
  | Just name <- header "code:" =
      let (body, rest) = span deeper ls
       in CodeBlock i name (intercalate "\n" (map (drop (i + 1)) body))
            : parseBlocks rest
  | Just name <- header "table:" =
      let (body, rest) = span deeper ls
          cells = map (map (parseInline topCtx) . splitOn '\t' . drop (i + 1)) body
       in Table i name cells : parseBlocks rest
  | otherwise = Line i (parseLine (drop i l)) : parseBlocks ls
  where
    i = indentOf l
    deeper x = indentOf x > i
    header prefix = case stripPrefix prefix (drop i l) of
      Just name@(_ : _) -> Just name
      _ -> Nothing

indentOf :: String -> Int
indentOf = length . takeWhile isSpace

splitOn :: Char -> String -> [String]
splitOn sep s = case break (== sep) s of
  (a, []) -> [a]
  (a, _ : rest) -> a : splitOn sep rest

------------------------------------------------------------------------------
-- 行頭でのみ有効な記法

-- | 1 行 (インデントを除いた部分) をノード列にする。
parseLine :: String -> [Node]
parseLine s = case s of
  '>' : rest -> [Quote (parseInline topCtx {ctxQuoted = True} rest)]
  '?' : ' ' : rest@(_ : _) -> [Helpfeel rest]
  c : ' ' : rest@(_ : _)
    | c `elem` "$%"
    , Nothing <- search codePattern s ->
        [CommandLine c rest]
  _
    | (n@(_ : _), '.' : ' ' : rest) <- span isDigit s ->
        [NumberList n (parseInline topCtx rest)]
    | otherwise -> parseInline topCtx s

------------------------------------------------------------------------------
-- インライン記法

data Ctx = Ctx
  { ctxNested :: Bool -- ^ 装飾や強調の内側か
  , ctxQuoted :: Bool -- ^ 引用の内側か
  }

topCtx :: Ctx
topCtx = Ctx False False

data NodeParser = NodeParser
  { trigger :: Char -- ^ マッチするなら必ず含まれる文字 (高速化のための事前チェック)
  , parseOnNested :: Bool
  , parseOnQuoted :: Bool
  , nodePatterns :: [Pattern]
  , createNode :: Ctx -> String -> [Node]
  , yieldTo :: [P]
  -- ^ これらのパターンのマッチが自分のマッチを包んでいたら譲る。
  -- @[* 太字 `code`]@ のように装飾の中にコードがある場合に、装飾を優先するため
  }

-- | 譲る相手のいないパーサー
parser :: Char -> Bool -> Bool -> [Pattern] -> (Ctx -> String -> [Node]) -> NodeParser
parser t n q ps c = NodeParser t n q ps c []

parseInline :: Ctx -> String -> [Node]
parseInline _ "" = []
parseInline ctx s = go nodeParsers
  where
    go [] = [Plain s]
    go (np : rest)
      | ctxNested ctx && not (parseOnNested np) = go rest
      | ctxQuoted ctx && not (parseOnQuoted np) = go rest
      | trigger np `notElem` s = go rest
      | Just (Found l m r) <- listToMaybe (mapMaybe (`search` s) (nodePatterns np)) =
          if not (ctxNested ctx) && any (encloses l m) (yieldTo np)
            then go rest
            else parseInline ctx l ++ createNode np ctx m ++ parseInline ctx r
      | otherwise = go rest
    -- 最も左のマッチが [start, end) を包むか
    encloses l m p = case search (anywhere p) s of
      Just (Found l' m' _) ->
        length l' <= length l && length l' + length m' >= length l + length m
      Nothing -> False

-- | 優先順位順
nodeParsers :: [NodeParser]
nodeParsers =
  [ NodeParser '`' True True [codePattern] (\_ raw -> [Code (inner 1 1 raw)]) [decorationP, strongP]
  , parser '[' False True formulaPatterns (const formulaNode)
  , parser '[' False True [anywhere blankP] (\_ raw -> [Blank (inner 1 1 raw)])
  , parser '[' False True [anywhere decorationP] decorationNode
  , parser '[' False True [anywhere strongImageP] (\_ raw -> [imageNode True (inner 2 2 raw)])
  , parser '[' False True [anywhere strongIconP] (\_ raw -> iconNodes True (inner 2 2 raw))
  , parser '[' False True [anywhere strongP] (\ctx raw -> [Strong (parseInline ctx {ctxNested = True} (inner 2 2 raw))])
  , parser '[' True True (map anywhere imagePs) (\_ raw -> [imageNode False (inner 1 1 raw)])
  , parser ':' True True (map anywhere externalLinkPs) (const externalLinkNode)
  , parser '[' True True [anywhere iconP] (\_ raw -> iconNodes False (inner 1 1 raw))
  , parser '[' False True (map anywhere googleMapPs) (const googleMapNode)
  , parser '[' True True [anywhere internalLinkP] (const internalLinkNode)
  , parser '#' False True [hashTagPattern] (const hashTagNode)
  ]

-- | 前後 n, m 文字を落とす
inner :: Int -> Int -> String -> String
inner n m = dropEnd m . drop n

dropEnd :: Int -> [a] -> [a]
dropEnd n xs = take (length xs - n) xs

trim :: String -> String
trim = dropWhileEnd' isSpace . dropWhile isSpace
  where
    dropWhileEnd' f = reverse . dropWhile f . reverse

------------------------------------------------------------------------------
-- 共通部品

-- | @https?://@
urlScheme :: P
urlScheme = string "http" <.> optional (char 's') <.> string "://"

-- | @[^\s\]]@
urlChar :: P
urlChar = satisfy (\c -> not (isSpace c) && c /= ']')

-- | @https?://[^\s\]]+@
bracketUrl :: P
bracketUrl = urlScheme <.> many1 urlChar

-- | @https?://[^\s\]]+\.(?:png|jpe?g|gif|svg|webp)(?:\?[^\]\s]+)?@
imageUrl :: P
imageUrl =
  urlScheme
    <.> many1 urlChar
    <.> char '.'
    <.> choice (map stringCI ["png", "jpg", "jpeg", "gif", "svg", "webp"])
    <.> optional (char '?' <.> many1 urlChar)

-- | @https?://(?:[0-9a-z-]+\.)?gyazo\.com/[0-9a-f]{32}@
gyazoUrl :: P
gyazoUrl =
  urlScheme
    <.> optional (many1 (oneOf (['0' .. '9'] ++ ['a' .. 'z'] ++ "-")) <.> char '.')
    <.> string "gyazo.com/"
    <.> exactly 32 (oneOf (['0' .. '9'] ++ ['a' .. 'f']))

------------------------------------------------------------------------------
-- 各ノード

codePattern :: Pattern
codePattern = anywhere (char '`' <.> lazyMany anyChar <.> char '`')

formulaPatterns :: [Pattern]
formulaPatterns =
  map
    anywhere
    [ string "[$ " <.> lazyMany1 anyChar <.> string " ]"
    , string "[$ " <.> many1 (noneOf "]") <.> char ']'
    ]

formulaNode :: String -> [Node]
formulaNode raw
  | " ]" `isSuffixOf` raw = [Formula (inner 3 2 raw)]
  | otherwise = [Formula (inner 3 1 raw)]

blankP :: P
blankP = char '[' <.> many1 space <.> char ']'

decoChars :: [Char]
decoChars = "!\"#%&'()*+,-./{|}<>_~"

-- | @\[[!"#%&'()*+,\-./{|}<>_~]+ (?:\[[^[\]]+\]|[^\]])+\]@
--
-- 素直に書くと、閉じ括弧がない場合に指数的なバックトラックが起こるので
-- 線形時間で同じ結果を返すように手書きしている。
decorationP :: P
decorationP ('[' : s1)
  | (_ : _, ' ' : body) <- span (`elem` decoChars) s1 =
      maybe [] pure (scanBody body)
  where
    -- 本文中の "]" は "[x]" の閉じ括弧としてのみ現れてよい。
    -- 最後に到達できる "]" で終わるのが欲張りマッチの結果になる。
    scanBody = go (0 :: Int) Nothing Nothing
    go _ _ best [] = best
    go n open best (c : cs)
      | c == ']' =
          let best' = if n > 0 then Just cs else best
           in case open of
                Just k | k > 0 -> go (n + 1) Nothing best' cs
                _ -> best'
      | c == '[' = go (n + 1) (Just (0 :: Int)) best cs
      | otherwise = go (n + 1) (fmap (+ 1) open) best cs
decorationP _ = []

decorationNode :: Ctx -> String -> [Node]
decorationNode ctx raw =
  let body = inner 1 1 raw
      (rawDecos, rest) = break (== ' ') body
      text = drop 1 rest
      stars = length (filter (== '*') rawDecos)
      bold = [Bold (min stars 10) | stars > 0]
      others = map DecoChar (nub (filter (/= '*') rawDecos))
   in [Decoration (bold ++ others) (parseInline ctx {ctxNested = True} text)]

strongImageP :: P
strongImageP = string "[[" <.> (imageUrl <||> gyazoUrl) <.> string "]]"

strongIconP :: P
strongIconP =
  string "[["
    <.> many (noneOf "[]")
    <.> string ".icon"
    <.> optional (char '*' <.> many1 digit)
    <.> string "]]"

strongP :: P
strongP =
  string "[["
    <.> many1 (noneOf "[" <||> (char '[' <.> noneOf "["))
    <.> string "]]"

imagePs :: [P]
imagePs =
  [ char '[' <.> imageUrl <.> optLink <.> char ']'
  , char '[' <.> bracketUrl <.> many1 space <.> imageUrl <.> char ']'
  , char '[' <.> gyazoUrl <.> optional (string "/raw") <.> optLink <.> char ']'
  , char '[' <.> bracketUrl <.> many1 space <.> gyazoUrl <.> optional (string "/raw") <.> char ']'
  ]
  where
    optLink = optional (many1 space <.> bracketUrl)

imageNode :: Bool -> String -> Node
imageNode strong body = case words body of
  [a, b] | not (isImage a) -> Image (src b) a strong
  [a, b] -> Image (src a) b strong
  _ -> Image (src body) "" strong
  where
    isImage x = fullMatch (imageUrl <||> (gyazoUrl <.> optional (string "/raw"))) x
    src x
      | fullMatch gyazoUrl x = x ++ "/thumb/1000"
      | otherwise = x

iconP :: P
iconP =
  char '['
    <.> many (noneOf "[]")
    <.> string ".icon"
    <.> optional (char '*' <.> oneOf ['1' .. '9'] <.> many digit)
    <.> char ']'

iconNodes :: Bool -> String -> [Node]
iconNodes strong body =
  let (path, numPart) = splitLast ".icon" body
      num = case numPart of
        '*' : ds | not (null ds) -> read ds
        _ -> 1 :: Int
      pathType = if "/" `isPrefixOf` path then Root else Relative
   in replicate (min num 100) (Icon path pathType strong)

-- | 最後に出現する区切り文字列で分割する
splitLast :: String -> String -> (String, String)
splitLast sep s = go (length s - length sep)
  where
    go i
      | i < 0 = (s, "")
      | sep `isPrefixOf` drop i s = (take i s, drop (i + length sep) s)
      | otherwise = go (i - 1)

externalLinkPs :: [P]
externalLinkPs =
  [ -- [https://example.com 説明]
    char '[' <.> bracketUrl <.> many1 space <.> many (noneOf "]") <.> nonSpace <.> char ']'
  , -- [説明 https://example.com]
    char '[' <.> many (noneOf "[]") <.> nonSpace <.> many1 space <.> bracketUrl <.> char ']'
  , -- [https://example.com]
    char '[' <.> bracketUrl <.> char ']'
  , -- https://example.com
    urlScheme <.> many nonSpace
  ]

externalLinkNode :: String -> [Node]
externalLinkNode raw
  | '[' : _ <- raw =
      let body = inner 1 1 raw
       in if fullMatch (urlScheme <.> many nonSpace) (takeWhile (not . isSpace) body)
            then
              let (href, content) = break isSpace body
               in [Link Absolute href (trim content)]
            else
              let (content, href) = breakLastSpace body
               in [Link Absolute href (trim content)]
  | otherwise = [Link Absolute raw ""]
  where
    breakLastSpace b =
      let rb = reverse b
          (rhref, rcontent) = break isSpace rb
       in (reverse rcontent, reverse rhref)

googleMapPs :: [P]
googleMapPs =
  [ char '[' <.> coordP <.> optional (many1 space <.> many (noneOf "]")) <.> char ']'
  , char '[' <.> many (noneOf "]") <.> many1 space <.> coordP <.> char ']'
  ]

-- | @([NS])(\d+(?:\.\d+)?),([EW])(\d+(?:\.\d+)?),Z(\d+)@
coordP :: P
coordP =
  oneOf "NS" <.> num <.> char ',' <.> oneOf "EW" <.> num <.> string ",Z" <.> many1 digit
  where
    num = many1 digit <.> optional (char '.' <.> many1 digit)

googleMapNode :: String -> [Node]
googleMapNode raw =
  let body = inner 1 1 raw
      ws = words body
      (coord, place)
        | (c : rest) <- ws, fullMatch coordP c = (c, unwords rest)
        | otherwise = (last ws, trim (dropEnd (length (last ws)) body))
   in case splitOn ',' coord of
        [ns : lat, ew : lng, 'Z' : zoom] ->
          let lat' = (if ns == 'S' then "-" else "") ++ lat
              lng' = (if ew == 'W' then "-" else "") ++ lng
              at = "@" ++ lat' ++ "," ++ lng' ++ "," ++ zoom ++ "z"
              url
                | null place = "https://www.google.com/maps/" ++ at
                | otherwise = "https://www.google.com/maps/place/" ++ encodeURIComponent place ++ "/" ++ at
           in [GoogleMap place url]
        _ -> [Plain raw]

internalLinkP :: P
internalLinkP = char '[' <.> many1 (noneOf "[]") <.> char ']'

internalLinkNode :: String -> [Node]
internalLinkNode raw =
  let href = inner 1 1 raw
      pathType = if "/" `isPrefixOf` href then Root else Relative
   in [Link pathType href ""]

-- | @(?:^|\s)#\S+@
hashTagPattern :: Pattern
hashTagPattern isStart =
  (if isStart then pure else const []) <.> char '#' <.> many1 nonSpace
    <||> space <.> char '#' <.> many1 nonSpace

hashTagNode :: String -> [Node]
hashTagNode ('#' : tag) = [HashTag tag]
hashTagNode (c : '#' : tag) = [Plain [c], HashTag tag]
hashTagNode raw = [Plain raw]

------------------------------------------------------------------------------
-- URL エンコード

-- | JavaScript の encodeURIComponent
encodeURIComponent :: String -> String
encodeURIComponent = concatMap enc
  where
    enc c
      | isAscii c && (isAlphaNum c || c `elem` "-_.!~*'()") = [c]
      | otherwise = concatMap pct (utf8 (ord c))
    pct b = '%' : map toUpper (pad (showHex b ""))
    pad h = if length h < 2 then '0' : h else h

utf8 :: Int -> [Int]
utf8 n
  | n < 0x80 = [n]
  | n < 0x800 = [0xC0 .|. shiftR n 6, cont n]
  | n < 0x10000 = [0xE0 .|. shiftR n 12, cont (shiftR n 6), cont n]
  | otherwise = [0xF0 .|. shiftR n 18, cont (shiftR n 12), cont (shiftR n 6), cont n]
  where
    cont x = 0x80 .|. (x .&. 0x3F)
