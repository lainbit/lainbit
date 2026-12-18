module Lainbit.View.Page
  ( Workspace
  , page
  , topicNotes
  , itemNotes
  , roomNotes
  , beside
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Lainbit.Dom (pageTitle)
import Lainbit.Look as Look
import Lainbit.Markup as Markup
import Lainbit.Route (Route(Page), href)
import Lainbit.Types (Backlink, PageInfo, Roadmap, Topic)
import Lainbit.View.Cover as Cover
import Lainbit.Tree as Tree
import Lainbit.View.Icon as Icon
import Lainbit.View.Outliner as Outliner
import Lainbit.View.PageMark (pageMark)
import Lainbit.View.Parts (itemPage, notePages)
import Lainbit.Words.Outliner (words) as Writing
import Lainbit.Words.Pages (words)
import React.Basic (JSX, empty, keyed)
import React.Basic (fragment) as React
import React.Basic.DOM as R
import React.Basic.Events (handler_)

type Workspace =
  { outliner :: Outliner.Props -> JSX
  , cover :: Cover.Props -> JSX
  , pages :: Array PageInfo
  , plan :: Roadmap
  , onError :: String -> Effect Unit
  , onSaved :: Effect Unit
  , onRenamed :: { from :: String, to :: String } -> Effect Unit
  , onRemoved :: String -> Effect Unit
  , newPageIn :: String -> (String -> Effect Unit) -> Effect Unit
  , create :: Maybe String -> Effect Unit
  , live :: Outliner.Live
  }

page :: Workspace -> String -> JSX
page { outliner, cover, pages, plan, onError, onSaved, onRenamed, onRemoved, newPageIn, create, live } name = R.article
  { className: "page"
  , children:
      [ keyed name $ outliner
          { name
          , pages: map _.name pages
          , onError
          , onSaved
          , onRenamed
          , onRemoved
          , onNewPage: newPageIn name
          , live
          , tools: true
          , eager: true
          , tone: _.tone <<< Look.page Nothing name
          , header: \header -> cover { name, topic: Nothing, detail: empty, header, plain: isSubpage plan pages name }
          , footer: context plan pages create name
          }
      ]
  }

isSubpage :: Roadmap -> Array PageInfo -> String -> Boolean
isSubpage plan pages name = case Array.find (\found -> found.name == name) pages of
  Just found ->
    not found.journal
      && not (Array.any (\topic -> topic.title == name) plan.topics)
      && Array.length (Array.filter (not <<< _.journal) (Tree.ancestors pages name)) >= 1
  Nothing -> false

topicNotes :: Workspace -> Topic -> JSX
topicNotes workspace@{ pages, plan, create } topic = embedded workspace topic true topic.title (context plan (Array.filter (\other -> not (Array.elem other.name items)) pages) create topic.title)
  where
  items = Array.delete topic.title (notePages topic)

itemNotes :: Workspace -> Topic -> String -> Effect Unit -> JSX
itemNotes workspace topic item write =
  if not (Array.any (\other -> other.name == name) workspace.pages) then R.button { type: "button", className: "write-here", onClick: handler_ write, children: [ R.text Writing.words.writeHere ] }
  else embedded workspace topic false name (const empty)
  where
  name = itemPage topic item

roomNotes :: Workspace -> Topic -> JSX
roomNotes workspace topic = embedded workspace topic true topic.title (const empty)

embedded :: Workspace -> Topic -> Boolean -> String -> (Array Backlink -> JSX) -> JSX
embedded { outliner, pages, onError, onSaved, onRenamed, onRemoved, newPageIn, live } topic tools name footer = keyed (topic.slug <> name) $ outliner
  { name
  , pages: map _.name pages
  , onError
  , onSaved
  , onRenamed
  , onRemoved
  , onNewPage: newPageIn name
  , live
  , tools
  , eager: false
  , tone: const ""
  , header: const empty
  , footer
  }

context :: Roadmap -> Array PageInfo -> (Maybe String -> Effect Unit) -> String -> Array Backlink -> JSX
context plan pages create name links = React.fragment
  [ subpages
  , if Array.null links then empty else R.aside { className: "context", children: [ backlinks links ] }
  ]
  where
  subpages = R.section
    { className: "subpages"
    , children: map subpage (Tree.childrenOf pages name) <>
        [ R.button { type: "button", onClick: handler_ (create (Just name)), children: [ Icon.plus, R.text words.pageInside ] } ]
    }

  subpage child = R.a
    { key: child.name
    , href: href (Page child.name)
    , children: [ pageMark plan.topics child, R.text child.name ]
    }

beside :: Workspace -> Effect Unit -> String -> JSX
beside { outliner, pages, plan, onError, onSaved, onRenamed, onRemoved, newPageIn, live } close name = R.aside
  { className: "beside"
  , children:
      [ R.header_
          [ R.h2_ [ R.a { href: href (Page name), children: [ R.text (pageTitle name) ] } ]
          , R.button { type: "button", title: words.close, onClick: handler_ close, children: [ Icon.close ] }
          ]
      , keyed name $ outliner
          { name
          , pages: map _.name pages
          , onError
          , onSaved
          , onRenamed
          , onRemoved
          , onNewPage: newPageIn name
          , live
          , tools: true
          , eager: true
          , tone: _.tone <<< Look.page (Array.find (\t -> t.title == name) plan.topics) name
          , header: const empty
          , footer: const empty
          }
      ]
  }

backlinks :: Array Backlink -> JSX
backlinks links
  | Array.null links = empty
  | otherwise = R.section { className: "panel", children: [ R.h2_ [ R.text words.mentionedIn ] ] <> map backlink links }
      where
      backlink link = R.div
        { className: "backlink"
        , children:
            [ R.a { href: href (Page link.page), children: [ R.text (pageTitle link.page) ] }
            , R.p_ (Markup.render (Markup.withoutTask link.text))
            ]
        }
