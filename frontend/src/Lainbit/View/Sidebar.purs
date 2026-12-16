module Lainbit.View.Sidebar (Props, mkSidebar) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), maybe)
import Data.String (length, trim)
import Effect (Effect)
import Lainbit.Dom (blur, focusAt, keyHandler, onDragOver, onEdit, onMenu, pageTitle)
import Lainbit.Properties as Properties
import Lainbit.Route (Route(..), href)
import Lainbit.Tree (Placement, Target)
import Lainbit.Tree as Tree
import Lainbit.Types (PageInfo, Topic)
import Lainbit.View.Icon as Icon
import Lainbit.View.PageMenu (mkPageMenu)
import Lainbit.View.PageMark (pageMark, pageTone)
import Lainbit.Words.Pages (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault, stopPropagation)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (Component, component, useEffect, useState', (/\))
import React.Basic.Hooks as React

type Props =
  { route :: Route
  , pages :: Array PageInfo
  , topics :: Array Topic
  , open :: Array String
  , setOpen :: (Array String -> Array String) -> Effect Unit
  , onCreate :: Maybe String -> Effect Unit
  , onArrange :: Placement -> Effect Unit
  , onSet :: String -> Properties.Property -> Maybe String -> Effect Unit
  , onRename :: String -> String -> Effect Unit
  , onDuplicate :: String -> Effect Unit
  , onShare :: String -> Effect Unit
  , onRemove :: String -> Effect Unit
  , onBeside :: String -> Effect Unit
  , fixed :: JSX
  , foot :: JSX
  }

mkSidebar :: Component Props
mkSidebar = do
  pageMenu <- mkPageMenu
  component "Sidebar" \props -> React.do
    dragged /\ setDragged <- useState' (Nothing :: Maybe String)
    over /\ setOver <- useState' (Nothing :: Maybe Target)
    menu /\ setMenu <- useState' (Nothing :: Maybe { name :: String, x :: Number, y :: Number })
    renaming /\ setRenaming <- useState' (Nothing :: Maybe { name :: String, text :: String })

    let
      { route, pages, open, setOpen } = props

      current = case route of
        Page name -> name
        _ -> ""

      trail = map _.name (Tree.ancestors pages current)

    useEffect (map _.name renaming) do
      for_ renaming \r -> focusAt "rename-page" (length r.text)
      pure (pure unit)

    useEffect { current, trail } do
      setOpen (Array.nub <<< (_ <> trail))
      pure (pure unit)

    let
      toggle name = setOpen \names -> if Array.elem name names then Array.delete name names else Array.snoc names name

      arrange placed = do
        props.onArrange placed
        for_ placed.parent \parent -> setOpen (Array.nub <<< flip Array.snoc parent)

      placement target = dragged >>= \name -> Tree.place pages name target

      hover target = when (over /= Just target) (setOver (target <$ placement target))

      targetAt name height
        | height < 0.28 = Tree.Above name
        | height > 0.72 = Tree.Below name
        | otherwise = Tree.Within name

      finish = do
        setDragged Nothing
        setOver Nothing

      drop = handler (preventDefault <<< stopPropagation) \_ -> do
        for_ (over >>= placement) arrange
        finish

      dropClass name
        | over == Just (Tree.Above name) = " drop-above"
        | over == Just (Tree.Within name) = " drop-inside"
        | over == Just (Tree.Below name) = " drop-below"
        | otherwise = ""

      create parent = do
        for_ parent \name -> setOpen (Array.nub <<< flip Array.snoc name)
        props.onCreate parent

      label page = R.span { className: "tree-name", children: [ R.text (pageTitle page.name) ] }

      rowClass page = "tree-row " <> pageTone props.topics page <> if page.name == current then " is-active" else ""

      openMenu page = onMenu \{ x, y } -> setMenu (Just { name: page.name, x, y })

      isTopic page = Array.any (\t -> t.title == page.name) props.topics

      startRenaming page = unless (isTopic page) (setRenaming (Just { name: page.name, text: page.name }))

      commit { name, text } = do
        setRenaming Nothing
        let wanted = trim text
        when (wanted /= "" && wanted /= name) (props.onRename name wanted)

      renameField r = R.input
        { id: "rename-page"
        , className: "rename-page"
        , title: words.pageName
        , value: r.text
        , onChange: onEdit \edit -> setRenaming (Just (r { text = edit.value }))
        , onBlur: handler_ (commit r)
        , onKeyDown: keyHandler \press -> case press.key of
            "Enter" -> Just (blur "rename-page")
            "Escape" -> Just (setRenaming Nothing)
            _ -> Nothing
        }

      moreButton page = R.button
        { className: "tree-more"
        , type: "button"
        , title: words.optionsFor page.name
        , onClick: openMenu page
        , children: [ Icon.more ]
        }

      menuView { name, x, y } = case Array.find (\p -> p.name == name) pages of
        Nothing -> empty
        Just page -> pageMenu
          { page
          , x
          , y
          , steps: Tree.steps pages page
          , isTopic: isTopic page
          , onSet: props.onSet name
          , onMove: \target -> for_ (Tree.place pages name target) arrange
          , onBeside: props.onBeside name
          , onCreate: create (Just name)
          , onRename: startRenaming page
          , onDuplicate: props.onDuplicate name
          , onShare: props.onShare name
          , onRemove: props.onRemove name
          , onClose: setMenu Nothing
          }

      addButton page = R.button
        { className: "tree-add"
        , type: "button"
        , title: words.newPageIn page.name
        , onClick: handler_ (create (Just page.name))
        , children: [ Icon.plus ]
        }

      pinnedRow page = R.li
        { key: page.name
        , children:
            [ R.div
                { className: rowClass page
                , onContextMenu: openMenu page
                , children: [ R.a { href: href (Page page.name), title: page.name, children: [ pageMark props.topics page, label page ] }, moreButton page ]
                }
            ]
        }

      pageRow page =
        let
          children = Tree.childrenOf pages page.name
          isParent = not (Array.null children)
          isOpen = isParent && Array.elem page.name open
          mark = pageMark props.topics page
        in
          R.li
            { key: page.name
            , children:
                [ R.div
                    { className: rowClass page <> dropClass page.name <> if dragged == Just page.name then " is-dragged" else ""
                    , draggable: map _.name renaming /= Just page.name
                    , onContextMenu: openMenu page
                    , onDragStart: handler stopPropagation \_ -> setDragged (Just page.name)
                    , onDragEnd: handler_ finish
                    , onDragOver: onDragOver \height -> hover (targetAt page.name height)
                    , onDrop: drop
                    , children:
                        [ if isParent then R.button
                            { className: if isOpen then "tree-toggle is-open" else "tree-toggle"
                            , type: "button"
                            , title: if isOpen then words.collapse else words.expand
                            , onClick: handler_ (toggle page.name)
                            , children: [ mark, Icon.chevron ]
                            }
                          else empty
                        , case renaming of
                            Just r | r.name == page.name -> renameField r
                            _ -> R.a
                              { href: href (Page page.name)
                              , draggable: false
                              , title: page.name
                              , onDoubleClick: handler_ (startRenaming page)
                              , children: [ if isParent then empty else mark, label page ]
                              }
                        , moreButton page
                        , addButton page
                        ]
                    }
                , if isOpen then R.ul_ (map pageRow children) else empty
                ]
            }

      pinned = Array.filter (\p -> Properties.has Properties.Pinned p.properties) pages

    pure $ R.aside
      { className: "sidebar"
      , children:
          [ R.div
              { className: "tree"
              , onDragOver: onDragOver \_ -> hover Tree.End
              , onDrop: drop
              , children:
                  [ props.fixed
                  , if Array.null pinned then empty else R.ul { className: "pinned", children: map pinnedRow pinned }
                  , R.ul
                      { className: if over == Just Tree.End then "pages drop-end" else "pages"
                      , children: map pageRow (Tree.roots pages)
                      }
                  , R.button { className: "new-page", type: "button", title: "Alt+N", onClick: handler_ (create Nothing), children: [ Icon.plus, R.text words.newPage ] }
                  ]
              }
          , props.foot
          , maybe empty menuView menu
          ]
      }
