{-# LANGUAGE OverloadedStrings #-}

-- | Scrapbox のエクスポート JSON の読み込み。
module Scrapbox.Export
  ( Export (..)
  , Page (..)
  , decodeExport
  , readExport
  , pageBody
  ) where

import Data.Aeson (FromJSON (..), Value (..), eitherDecodeFileStrict', eitherDecodeStrict', withObject, (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.ByteString (ByteString)
import Data.Text (Text)

data Export = Export
  { exportName :: Maybe Text -- ^ プロジェクト名 (エクスポートに含まれていれば)
  , exportPages :: [Page]
  }
  deriving (Eq, Show)

data Page = Page
  { pageTitle :: Text
  , pageLines :: [Text] -- ^ 先頭はタイトル行
  , pageUpdated :: Maybe Integer -- ^ UNIX 時刻 (秒)
  }
  deriving (Eq, Show)

instance FromJSON Export where
  parseJSON = withObject "Export" $ \o ->
    Export
      <$> o .:? "name"
      <*> o .: "pages"

instance FromJSON Page where
  parseJSON = withObject "Page" $ \o ->
    Page
      <$> o .: "title"
      <*> (o .: "lines" >>= traverse lineText)
      <*> o .:? "updated"

-- | 行は文字列 (通常のエクスポート) か、
-- @{"text": ...}@ オブジェクト (メタデータ付きエクスポート) のどちらか
lineText :: Value -> Parser Text
lineText (String t) = pure t
lineText v = withObject "Line" (.: "text") v

decodeExport :: ByteString -> Either String Export
decodeExport = eitherDecodeStrict'

readExport :: FilePath -> IO (Either String Export)
readExport = eitherDecodeFileStrict'

-- | タイトル行を除いた本文の行。
-- 先頭行がタイトルと異なる場合もあるが、Scrapbox の表示に合わせて常に読み飛ばす
pageBody :: Page -> [Text]
pageBody = drop 1 . pageLines
