{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (forM_, when)
import Data.Aeson (FromJSON (..), Value (..), eitherDecodeFileStrict', withObject, (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Obsidian.Render (Options (..), convertPage, defaultOptions, pageFileName)
import System.Directory (createDirectoryIfMissing, doesFileExist, setModificationTime)
import System.Environment (getArgs, getProgName)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

------------------------------------------------------------------------------
-- エクスポート JSON

newtype Export = Export [Page]

data Page = Page
  { pageTitle :: Text
  , pageLines :: [Text]
  , pageUpdated :: Maybe Integer
  }

instance FromJSON Export where
  parseJSON = withObject "Export" $ \o -> Export <$> o .: "pages"

instance FromJSON Page where
  parseJSON = withObject "Page" $ \o ->
    Page
      <$> o .: "title"
      <*> (o .: "lines" >>= traverse lineText)
      <*> o .:? "updated"

-- | 行は文字列 (通常のエクスポート) か、
-- {"text": ...} オブジェクト (メタデータ付きエクスポート) のどちらか
lineText :: Value -> Parser Text
lineText (String t) = pure t
lineText v = withObject "Line" (.: "text") v

------------------------------------------------------------------------------
-- CLI

data Args = Args
  { argInput :: FilePath
  , argProject :: String
  , argOutDir :: FilePath
  }

usage :: IO String
usage = do
  prog <- getProgName
  pure $
    unlines
      [ "Usage: " ++ prog ++ " [-o OUTDIR] SCRAPBOX_EXPORTED_FILE.json [PROJECT_NAME]"
      , ""
      , "  Convert a Scrapbox export JSON into a folder of markdown files for Obsidian."
      , ""
      , "  PROJECT_NAME  project used as the source of icons (default: PROJECT_NAME)"
      , "  -o OUTDIR     output directory (default: ./obsidianPages)"
      ]

parseArgs :: [String] -> Either String Args
parseArgs = go Nothing []
  where
    go _ _ ("-o" : []) = Left "-o requires a directory"
    go _ pos ("-o" : dir : rest) = go (Just dir) pos rest
    go out pos (a : rest) = go out (pos ++ [a]) rest
    go out pos [] = case pos of
      [input] -> Right (Args input (projectName defaultOptions) (outDir out))
      [input, project] -> Right (Args input project (outDir out))
      _ -> Left "wrong number of arguments"
    outDir = maybe "obsidianPages" id

main :: IO ()
main = do
  rawArgs <- getArgs
  when (any (`elem` ["-h", "--help"]) rawArgs) $ usage >>= putStr >> exitSuccess
  args <- case parseArgs rawArgs of
    Right a -> pure a
    Left err -> do
      hPutStrLn stderr ("error: " ++ err)
      usage >>= hPutStr' >> exitFailure

  exists <- doesFileExist (argInput args)
  when (not exists) $ hPutStrLn stderr "the file was not found" >> exitFailure

  Export pages <-
    eitherDecodeFileStrict' (argInput args) >>= \case
      Right e -> pure e
      Left err -> hPutStrLn stderr ("failed to parse JSON: " ++ err) >> exitFailure

  let opts = Options {projectName = argProject args}
  createDirectoryIfMissing True (argOutDir args)
  forM_ pages $ \page -> do
    let path = argOutDir args </> pageFileName (T.unpack (pageTitle page))
        md = convertPage opts (map T.unpack (pageTitle page : pageLinesWithoutTitle page))
    BS.writeFile path (TE.encodeUtf8 (T.pack md))
    forM_ (pageUpdated page) $ \t ->
      setModificationTime path (posixSecondsToUTCTime (fromInteger t))
  putStrLn ("converted " ++ show (length pages) ++ " pages into " ++ argOutDir args)
  where
    hPutStr' = mapM_ (hPutStrLn stderr) . lines

-- | lines の先頭はタイトル行。空ページ対策でタイトルとは別に持つ
pageLinesWithoutTitle :: Page -> [Text]
pageLinesWithoutTitle page = drop 1 (pageLines page)
