-- | Scrapbox 記法の構文木。
-- @\@progfay/scrapbox-parser@ の Block / Node をおおむね踏襲している。
module Scrapbox.Types
  ( Block (..)
  , Node (..)
  , Deco (..)
  , PathType (..)
  ) where

data Block
  = Title String
  | CodeBlock
      { blockIndent :: Int
      , blockFileName :: String
      , codeContent :: String
      }
  | Table
      { blockIndent :: Int
      , blockFileName :: String
      , tableCells :: [[[Node]]]
      }
  | Line
      { blockIndent :: Int
      , lineNodes :: [Node]
      }
  deriving (Eq, Show)

-- | リンク・アイコンのパスの種類
data PathType
  = Relative -- ^ @[page]@
  | Root -- ^ @[/project/page]@
  | Absolute -- ^ @[https://example.com]@
  deriving (Eq, Show)

-- | 文字装飾 @[*/~ text]@
data Deco
  = Bold Int -- ^ @*@ の個数 (1〜10)
  | DecoChar Char -- ^ @*@ 以外の装飾文字
  deriving (Eq, Show)

data Node
  = Quote [Node]
  | Helpfeel String
  | CommandLine Char String
  | NumberList String [Node]
  | Code String
  | Formula String
  | Blank String
  | Decoration [Deco] [Node]
  | Strong [Node]
  | Image
      { imageSrc :: String
      , imageLink :: String
      , imageStrong :: Bool
      }
  | Icon
      { iconPath :: String
      , iconPathType :: PathType
      , iconStrong :: Bool
      }
  | Link
      { linkPathType :: PathType
      , linkHref :: String
      , linkContent :: String
      }
  | GoogleMap
      { mapPlace :: String
      , mapUrl :: String
      }
  | HashTag String
  | Plain String
  deriving (Eq, Show)
