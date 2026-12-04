-- | 正規表現の代わりに使う、小さなバックトラッキング・マッチャーのコンビネータ。
--
-- @P@ は入力を受け取り、マッチ後の「残り」の候補を優先順に返す。
-- 先頭の候補が JavaScript の正規表現エンジンが選ぶマッチに対応する
-- （欲張り / 非欲張りの量指定子、選択の左優先を再現している）。
module Scrapbox.Matcher
  ( P
  , Pattern
  , Found (..)
    -- * 1 文字
  , satisfy
  , anyChar
  , char
  , oneOf
  , noneOf
  , space
  , nonSpace
  , digit
    -- * 文字列
  , string
  , stringCI
    -- * 組み合わせ
  , (<.>)
  , (<||>)
  , choice
  , many
  , many1
  , lazyMany
  , lazyMany1
  , optional
  , exactly
  , eof
    -- * 実行
  , anywhere
  , atLineStart
  , search
  , fullMatch
  ) where

import Data.Char (isDigit, isSpace, toLower)
import Data.List (stripPrefix)

-- | マッチャー。残りの入力の候補を優先順に返す。
type P = String -> [String]

-- | 検索位置が対象文字列の先頭かどうか (@^@ 用) を受け取るマッチャー。
type Pattern = Bool -> P

data Found = Found
  { foundBefore :: String
  , foundMatch  :: String
  , foundAfter  :: String
  }
  deriving (Eq, Show)

satisfy :: (Char -> Bool) -> P
satisfy f (c : cs) | f c = [cs]
satisfy _ _ = []

anyChar :: P
anyChar = satisfy (const True)

char :: Char -> P
char c = satisfy (== c)

oneOf :: [Char] -> P
oneOf cs = satisfy (`elem` cs)

noneOf :: [Char] -> P
noneOf cs = satisfy (`notElem` cs)

-- | JavaScript の @\\s@
space :: P
space = satisfy isSpace

-- | JavaScript の @\\S@
nonSpace :: P
nonSpace = satisfy (not . isSpace)

-- | JavaScript の @\\d@ (ASCII の数字のみ)
digit :: P
digit = satisfy isDigit

string :: String -> P
string pre s = maybe [] pure (stripPrefix pre s)

-- | 大文字小文字を区別しない文字列マッチ
stringCI :: String -> P
stringCI pre s =
  let (a, b) = splitAt (length pre) s
   in [b | length a == length pre, map toLower a == map toLower pre]

infixr 5 <.>

-- | 連接
(<.>) :: P -> P -> P
(p <.> q) s = p s >>= q

infixr 3 <||>

-- | 選択 (左優先)
(<||>) :: P -> P -> P
(p <||> q) s = p s ++ q s

choice :: [P] -> P
choice = foldr (<||>) (const [])

-- | 欲張りな @*@ 。p は空文字列にマッチしてはならない。
many :: P -> P
many p s = (p s >>= many p) ++ [s]

-- | 欲張りな @+@
many1 :: P -> P
many1 p = p <.> many p

-- | 非欲張りな @*?@
lazyMany :: P -> P
lazyMany p s = s : (p s >>= lazyMany p)

-- | 非欲張りな @+?@
lazyMany1 :: P -> P
lazyMany1 p = p <.> lazyMany p

-- | 欲張りな @?@
optional :: P -> P
optional p s = p s ++ [s]

-- | @{n}@
exactly :: Int -> P -> P
exactly n p
  | n <= 0 = pure
  | otherwise = p <.> exactly (n - 1) p

-- | @$@
eof :: P
eof s = [s | null s]

-- | 位置を問わないパターン
anywhere :: P -> Pattern
anywhere = const

-- | @^@ で始まるパターン
atLineStart :: P -> Pattern
atLineStart p isStart = if isStart then p else const []

-- | 最も左にあるマッチを探す (JavaScript の @RegExp.prototype.exec@ と同じ)。
search :: Pattern -> String -> Maybe Found
search pat = go True []
  where
    go isStart acc s = case pat isStart s of
      rest : _ ->
        let n = length s - length rest
         in Just (Found (reverse acc) (take n s) rest)
      [] -> case s of
        [] -> Nothing
        c : cs -> go False (c : acc) cs

-- | 文字列全体がマッチするか
fullMatch :: P -> String -> Bool
fullMatch p = any null . p
