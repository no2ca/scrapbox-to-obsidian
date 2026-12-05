-- | Scrapbox の URL を組み立てる。
module Scrapbox.Url
  ( encodeURIComponent
  , encodeTitle
  , pageUrl
  , rootPathUrl
  , iconUrl
  , rootIconUrl
  ) where

import Data.Bits (shiftR, (.&.), (.|.))
import Data.Char (isAlphaNum, isAscii, ord, toUpper)
import Numeric (showHex)

-- | JavaScript の @encodeURIComponent@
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

-- | ページタイトルを URL のパス要素にする。
-- Scrapbox と同じく空白は @_@ にしてからエンコードする。
encodeTitle :: String -> String
encodeTitle = encodeURIComponent . map (\c -> if c == ' ' then '_' else c)

-- | @https://scrapbox.io/<project>/<title>@
pageUrl :: String -> String -> String
pageUrl project title = "https://scrapbox.io/" ++ encodeTitle project ++ "/" ++ encodeTitle title

-- | @[/project/title]@ 形式のパスの URL。タイトル中の @/@ もエンコードする。
rootPathUrl :: String -> String
rootPathUrl path = case break (== '/') (dropWhile (== '/') path) of
  (project, '/' : title@(_ : _)) -> pageUrl project title
  (project, _) -> "https://scrapbox.io/" ++ encodeTitle project

-- | ページアイコンの画像 URL
iconUrl :: String -> String -> String
iconUrl project title =
  "https://scrapbox.io/api/pages/" ++ encodeTitle project ++ "/" ++ encodeTitle title ++ "/icon"

-- | @[/project/title.icon]@ 形式のアイコンの画像 URL
rootIconUrl :: String -> String
rootIconUrl path = case break (== '/') (dropWhile (== '/') path) of
  (project, '/' : title) -> iconUrl project title
  (project, _) -> "https://scrapbox.io/api/pages/" ++ encodeTitle project ++ "/icon"
