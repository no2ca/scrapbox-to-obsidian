-- | コマンドライン引数の解析
module Cli
  ( Args (..)
  , Command (..)
  , parseArgs
  , usage
  ) where

import Data.List (stripPrefix)
import Data.Maybe (fromMaybe)

data Args = Args
  { argInput :: FilePath
  , argProject :: Maybe String -- ^ 省略時はエクスポートのプロジェクト名を使う
  , argOutDir :: FilePath
  }
  deriving (Eq, Show)

data Command
  = Run Args
  | Help
  deriving (Eq, Show)

usage :: String -> String
usage prog =
  unlines
    [ "Usage: " ++ prog ++ " [-o OUTDIR] SCRAPBOX_EXPORTED_FILE.json [PROJECT_NAME]"
    , ""
    , "  Convert a Scrapbox export JSON into a folder of markdown files for Obsidian."
    , ""
    , "  PROJECT_NAME        project used as the source of icons"
    , "                      (default: the project name recorded in the export)"
    , "  -o, --output DIR    output directory (default: ./obsidianPages)"
    , "  -h, --help          show this help"
    ]

defaultOutDir :: FilePath
defaultOutDir = "obsidianPages"

parseArgs :: [String] -> Either String Command
parseArgs = go Nothing []
  where
    go out pos args = case args of
      [] -> finish out (reverse pos)
      a : rest
        | a `elem` ["-h", "--help"] -> Right Help
        | a == "--" -> finish out (reverse pos ++ rest)
        | a `elem` ["-o", "--output"] -> case rest of
            dir : rest' -> go (Just dir) pos rest'
            [] -> Left (a ++ " requires a directory")
        | Just dir <- stripPrefix "--output=" a -> go (Just dir) pos rest
        | Just dir@(_ : _) <- stripPrefix "-o" a -> go (Just dir) pos rest
        | '-' : _ : _ <- a -> Left ("unknown option: " ++ a)
        | otherwise -> go out (a : pos) rest
    finish out pos = case pos of
      [input] -> Right (Run (Args input Nothing (outDir out)))
      [input, project] -> Right (Run (Args input (Just project) (outDir out)))
      [] -> Left "missing input file"
      _ -> Left "too many arguments"
    outDir = fromMaybe defaultOutDir
