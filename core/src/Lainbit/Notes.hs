module Lainbit.Notes
  ( PageName
  , Page (..)
  , isJournal
  , PageInfo (..)
  , pageInfo
  , preview
  , links
  , sameName
  , nameKey
  , Backlink (..)
  , backlinks
  , Card (..)
  , allCards
  , solution
  , cardPrefix
  , relink
  ) where

import Data.Aeson (ToJSON)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Lainbit.Calendar (dayOf)
import Lainbit.Flashcard (Flashcard (..), Option (..), flashcards)
import Lainbit.Format (Kind (Done, Task), prefix)
import Lainbit.Outline
  ( Block (..)
  , pageLinks
  , pageProperties
  , renameLinks
  , withoutProperties
  )
import Lainbit.Picture qualified as Picture
import Lainbit.Properties (Properties)

type PageName = Text

data Page = Page
  { name :: PageName
  , blocks :: [Block]
  }
  deriving stock (Show, Eq)

isJournal :: PageName -> Bool
isJournal = isJust . dayOf

data PageInfo = PageInfo
  { name :: PageName
  , journal :: Bool
  , preview :: Text
  , links :: [PageName]
  , properties :: Properties
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON)

pageInfo :: Page -> PageInfo
pageInfo page =
  PageInfo
    { name = page.name
    , journal = isJournal page.name
    , preview = preview page
    , links = links page
    , properties = pageProperties page.blocks
    }

preview :: Page -> Text
preview page =
  case filter readable (map (T.strip . withoutProperties . (.text)) page.blocks) of
    [] -> ""
    text : _ -> T.takeWhile (/= '\n') text
  where
    readable text = not (T.null text || "```" `T.isPrefixOf` text || isJust (Picture.fromText text))

links :: Page -> [PageName]
links page = Map.elems (Map.fromList [(nameKey name, name) | b <- page.blocks, name <- pageLinks b.text])

nameKey :: PageName -> Text
nameKey = T.toCaseFold . T.strip

sameName :: PageName -> PageName -> Bool
sameName a b = nameKey a == nameKey b

data Backlink = Backlink
  { page :: PageName
  , text :: Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON)

backlinks :: PageName -> [Page] -> [Backlink]
backlinks target pages =
  [ Backlink {page = p.name, text = withoutProperties b.text}
  | p <- pages
  , not (sameName p.name target)
  , b <- p.blocks
  , any (sameName target) (pageLinks (withoutProperties b.text))
  ]

data Card = Card
  { cardId :: Text
  , page :: PageName
  , front :: Text
  , back :: [Block]
  , options :: Maybe [Option]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON)

solution :: Card -> [Block]
solution card = foldMap (map alternative) card.options <> card.back
  where
    alternative option = Block {indent = 0, text = prefix (if option.right then Done else Task) <> option.text}

cardPrefix :: PageName -> Text
cardPrefix name = nameKey name <> "::"

relink :: PageName -> PageName -> Page -> Page
relink old new page =
  Page
    { name = page.name
    , blocks =
        [Block {indent = b.indent, text = renameLinks (sameName old) new b.text} | b <- page.blocks]
    }

allCards :: [Page] -> [Card]
allCards pages =
  Map.elems . Map.fromList $
    [ ( identifier
      , Card {cardId = identifier, page = p.name, front = f.front, back = f.back, options = f.options}
      )
    | p <- pages
    , f <- flashcards p.blocks
    , let identifier = cardPrefix p.name <> f.front
    ]
