module Main (main) where

import Cli (Args (..), Command (..), parseArgs, usage)
import Control.Applicative ((<|>))
import Control.Exception (IOException, displayException, try)
import Control.Monad (forM, forM_, unless)
import Data.ByteString qualified as BS
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Obsidian.FileName (findCollisions, pageFileName)
import Obsidian.Render (Options (..), convertPage, defaultOptions)
import Scrapbox.Export (Export (..), Page (..), pageBody, readExport)
import System.Directory (createDirectoryIfMissing, doesFileExist, setModificationTime)
import System.Environment (getArgs, getProgName)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStr, hPutStrLn, hSetEncoding, stderr, stdout, utf8)

main :: IO ()
main = do
  -- ロケールに関係なくタイトル (日本語など) を表示できるようにする
  mapM_ (`hSetEncoding` utf8) [stdout, stderr]
  prog <- getProgName
  args <-
    fmap parseArgs getArgs >>= \case
      Right (Run a) -> pure a
      Right Help -> putStr (usage prog) >> exitSuccess
      Left err -> do
        hPutStrLn stderr ("error: " ++ err)
        hPutStr stderr (usage prog)
        exitFailure

  exists <- doesFileExist (argInput args)
  unless exists $ die ("file not found: " ++ argInput args)

  export <-
    readExport (argInput args) >>= \case
      Right e -> pure e
      Left err -> die ("failed to parse " ++ argInput args ++ ": " ++ err)

  let pages = exportPages export
      opts =
        defaultOptions
          { projectName =
              fromMaybe (projectName defaultOptions) $
                argProject args <|> fmap T.unpack (exportName export)
          }

  forM_ (findCollisions (map (T.unpack . pageTitle) pages)) $ \(file, titles) ->
    warn $
      "these pages map to the same file name " ++ quote file
        ++ " and may overwrite each other: " ++ unwords (map quote titles)

  createDirectoryIfMissing True (argOutDir args)
  failures <- fmap catMaybes . forM pages $ \page ->
    try (writePage opts (argOutDir args) page) >>= \case
      Right () -> pure Nothing
      Left e -> pure (Just (pageTitle page, e :: IOException))

  forM_ failures $ \(title, e) ->
    warn ("failed to write " ++ quote (T.unpack title) ++ ": " ++ displayException e)
  putStrLn $
    "converted " ++ show (length pages - length failures) ++ "/" ++ show (length pages)
      ++ " pages into " ++ argOutDir args
  unless (null failures) exitFailure

-- | 1 ページを変換して書き出し、更新日時をページに合わせる
writePage :: Options -> FilePath -> Page -> IO ()
writePage opts outDir page = do
  let title = T.unpack (pageTitle page)
      path = outDir </> pageFileName title
      md = convertPage opts (title : map T.unpack (pageBody page))
  BS.writeFile path (TE.encodeUtf8 (T.pack md))
  forM_ (pageUpdated page) $ \t ->
    setModificationTime path (posixSecondsToUTCTime (fromInteger t))

-- | エスケープせずに引用符で囲む (show だと日本語がエスケープされる)
quote :: String -> String
quote s = "\"" ++ s ++ "\""

warn :: String -> IO ()
warn msg = hPutStrLn stderr ("warning: " ++ msg)

die :: String -> IO a
die msg = hPutStrLn stderr ("error: " ++ msg) >> exitFailure
