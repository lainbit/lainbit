module Lainbit.Mobile.Screen.Note
  ( note
  , beneath
  , customizer
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, maybeToList)
import Data.Text qualified as T
import Lainbit.Calendar (titleOf)
import Lainbit.Editor (Msg (SetProperty))
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model hiding (Msg)
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Rich (runs)
import Lainbit.Mobile.Tokens
import Lainbit.Mobile.Writing (outline)
import Lainbit.Notes (Backlink (..), PageInfo (..), PageName, backlinks, isJournal, pageInfo)
import Lainbit.Tree qualified as Tree
import Native.View

note :: Model -> PageName -> View Model.Msg
note model name =
  column
    [keyed "note", padding 0 0 120 0]
    ([banner model name above, outline model name (Just 120)] <> beneath model [] name)
  where
    above = filter (not . (.journal)) (Tree.ancestors (map pageInfo model.pages) name)

beneath :: Model -> [PageName] -> PageName -> [View Model.Msg]
beneath model hidden name = inside : [mentions | not (null citing)]
  where
    infos = filter ((`notElem` hidden) . (.name)) (map pageInfo model.pages)
    links = (fst (lookOf model name)).tone
    citing = filter ((`notElem` hidden) . (.page)) (backlinks name model.pages)
    inside =
      column
        [keyed "inside", margin 12 20 12 14, gap 2]
        (map child (Tree.childrenOf infos name) <> [newInside])
    entry identity attrs mark lettered content =
      row
        ([keyed identity, hug, padding 6 10 6 6, gap 10] <> attrs)
        [mark, label ([keyed "name"] <> lettered) content]
    child info =
      entry
        info.name
        [onTap (Open info.name)]
        (pageMark info)
        ([ink foreground] <> body 500 18 <> [leading rowLeading])
        info.name
    newInside =
      entry
        "new-inside"
        [onTap (NewPage (Just name))]
        (icon "plus" 20 muted [keyed "plus"])
        ([ink muted] <> entryText <> [leading 24.75])
        "Página aqui dentro"
    rowLeading = 29.7
    mentions =
      column
        [keyed "mentions", margin 24 20 0 20, gap 14]
        ( label
            ( [ keyed "heading"
              , ink foreground
              , leading 23
              , tracking (-0.025)
              ]
                <> display 700 20
            )
            "Citada em"
            : zipWith mention [0 ..] citing
        )
    mention :: Int -> Backlink -> View Model.Msg
    mention index link =
      column
        [keyed (number index), onTap (Open link.page)]
        [ label ([keyed "page", ink links] <> copyText) (titleOf link.page)
        , rich ([keyed "text", ink muted] <> copyText) (runs "body" links link.text)
        ]

banner :: Model -> PageName -> [PageInfo] -> View Model.Msg
banner model name above
  | hasCover model name =
      cover
        hue
        picture
        (if isJust emoji then 50 else 54)
        142
        [trailOf hue.front]
        (coverWords hue.front 37)
  | otherwise =
      stack
        [keyed "cover", wide, margin 0 0 20 0]
        [column [keyed "words", wide, padding 78 20 8 20] (coverWords foreground 32), trailOf muted]
  where
    (hue, picture) = lookOf model name
    properties = propertiesOf model name
    emoji = Map.lookup "icone" properties
    pinned = Map.member "fixada" properties
    trailOf color
      | isJournal name = crumbs color [("Diário", Tab Journal)] (titleOf name)
      | otherwise =
          crumbs color (("Páginas", Tab Library) : [(info.name, Open info.name) | info <- above]) name
    coverWords color points =
      [ label
          ( [ keyed "emoji"
            , hug
            , ink color
            , margin 0 0 4 0
            ]
              <> body 400 36
              <> [leading 39.6]
          )
          shown
      | shown <- maybeToList emoji
      ]
        <> [title color points]
        <> [ label
               ( [ keyed "notice"
                 , ink color
                 , margin 6 0 0 0
                 ]
                   <> actionText
                   <> [leading 23.2]
               )
               problem
           | problem <- maybeToList model.notice
           ]
        <> [row [keyed "tools", margin 14 0 0 0, gap 8] [pin, customize]]
    title color points
      | isJournal name = label ([keyed "title"] <> lettered) (titleOf name)
      | otherwise =
          field
            ( [ keyed "title"
              , hint "Sem título"
              , tint color
              , onType (const . Naming name)
              , onSelect (\_ _ -> Naming name shown)
              ]
                <> lettered
                <> [caret 0 0 | untitled && model.naming == Just (name, "")]
            )
            shown
      where
        lettered = [ink color, leading (points * 0.98), tracking (-0.025)] <> display 800 points
        shown = fromMaybe (if untitled then "" else name) (lookup name (maybeToList model.naming))
    untitled = Tree.isUntitled name
    pin =
      stack
        ( circle 34
            <> [ keyed "pin"
               , fill (if pinned then accent else glass)
               , onTap (setting "fixada" (if pinned then Nothing else Just "sim"))
               ]
        )
        [ icon
            (if pinned then "pin-filled" else "pin")
            16
            (if pinned then darkInk else front)
            [ keyed "icon"
            , place Middle Middle
            ]
        ]
    customize =
      row
        [ keyed "customize"
        , height 34
        , padding 0 12 0 12
        , corner 17
        , gap 8
        , fill glass
        , onTap (Choose Customizing)
        ]
        [ icon "sliders" 16 front [keyed "icon"]
        , label ([keyed "text", ink front] <> body 650 14 <> [leading 23.1]) "Personalizar"
        ]
    setting property = Write name . pure . SetProperty property
    (glass, front)
      | hasCover model name = (faded paper 0.84, darkInk)
      | otherwise = (raised, foreground)

hasCover :: Model -> PageName -> Bool
hasCover model name = case Map.lookup "cover" (propertiesOf model name) of
  Just "shown" -> True
  Just "hidden" -> False
  _ -> usualCover model name

usualCover :: Model -> PageName -> Bool
usualCover model name = isJournal name || all (.journal) (Tree.ancestors (map pageInfo model.pages) name)

customizer :: Model -> PageName -> [View Model.Msg]
customizer model name =
  [ column [keyed "scrim", wide, tall, fill (faded shade 0.5), onTap Close] []
  , scroll
      [keyed "customizer", wide, tall, margin 54 20 90 20, corner 24, fill raised]
      ( column
          [keyed "options", padding 20 18 18 18]
          ( [ heading "Cor"
            , gridOf
                5
                6
                6
                (swatch Nothing muted : [swatch (Just colorName) colored.tone | (colorName, colored) <- palette])
            , divided "Ícone"
            , gridOf 7 4 4 (emojiCell Nothing : map (emojiCell . Just) emojis)
            , field
                ( [ keyed "other"
                  , margin 10 0 0 0
                  , padding 10 14 10 14
                  , corner radius.control
                  , fill bg
                  , ink foreground
                  , tint accent
                  , hint "Ou cole outro emoji"
                  , onType (\typed _ -> setting "icone" (nonEmpty (T.take 8 (T.strip typed))))
                  ]
                    <> asideText
                    <> [leading 22.5]
                )
                (fromMaybe "" chosenIcon)
            , divided "Capa"
            , row
                [ keyed "covers"
                , padding 4 4 4 4
                , corner radius.block
                , fill bg
                , gap 4
                ]
                [coverChoice True "Com capa", coverChoice False "Sem capa"]
            , divided "Desenho"
            , gridOf 4 6 6 (scene "nenhuma" "Nenhum" : [scene sceneName title | (sceneName, title) <- scenes])
            ]
              <> [removal | not (isJournal name)]
          )
      )
  ]
  where
    (hue, _) = lookOf model name
    properties = propertiesOf model name
    chosenIcon = Map.lookup "icone" properties
    setting property value = Write name [SetProperty property value]
    nonEmpty typed = if T.null typed then Nothing else Just typed
    heading title =
      label
        ( [ keyed title
          , ink muted
          , tracking 0.08
          , margin 0 2 10 2
          ]
            <> body 700 12
            <> [leading 12.6]
        )
        (T.toUpper title)
    divided title =
      column
        [keyed (title <> "-section"), margin 20 0 0 0, gap 16]
        [ column [keyed "rule", height 1, fill (faded foreground 0.07)] []
        , heading title
        ]
    outlined active color = [stroke 2 color | active]
    swatch value color =
      let active = value == Map.lookup "cor" properties
       in stack
            ( [ keyed (fromMaybe "none" value)
              , grow
              , height 44
              , corner radius.block
              , fill (faded color (if active then 0.24 else 0.09))
              , onTap (setting "cor" value)
              ]
                <> outlined active color
            )
            [mask "bear" 28 color [keyed "bear", place Middle Middle]]
    emojiCell value =
      let active = value == chosenIcon
       in stack
            ( [ keyed (fromMaybe "none" value)
              , grow
              , height 44
              , corner radius.control
              , onTap (setting "icone" value)
              ]
                <> ([fill (faded accent 0.18) | active])
                <> outlined active accent
            )
            [ case value of
                Nothing -> icon "close" 16 muted [keyed "none", place Middle Middle]
                Just emoji ->
                  label
                    ( [ keyed "emoji"
                      , ink foreground
                      , place Middle Middle
                      ]
                        <> glyph 20
                    )
                    emoji
            ]
    coverChoice wanted title =
      let active = wanted == hasCover model name
          wording = if wanted then "shown" else "hidden"
       in label
            ( [ keyed title
              , grow
              , centered
              , corner radius.menu
              , padding 8 10 8 10
              , ink (if active then foreground else muted)
              , onTap (setting "cover" (if wanted == usualCover model name then Nothing else Just wording))
              ]
                <> [fill raised | active]
                <> captionText
                <> [leading 21]
            )
            title
    scene value title =
      let active = Just value == Map.lookup "capa" properties
       in column
            ( [ keyed value
              , grow
              , height 92
              , padding 8 4 8 4
              , corner radius.block
              , gap 6
              , onTap (setting "capa" (if active then Nothing else Just value))
              ]
                <> ([fill (faded accent 0.14) | active])
                <> outlined active accent
            )
            [ if value == "nenhuma"
                then
                  column
                    [ keyed "blank"
                    , height 52
                    , corner radius.control
                    , stroke 2 (faded muted 0.6)
                    ]
                    []
                else
                  stack
                    [ keyed "tile"
                    , height 52
                    , corner radius.control
                    , fill hue.tone
                    ]
                    [image [keyed "art", wide, tall, contain, pad 4] (drawing value)]
            , label
                ( [ keyed "title"
                  , centered
                  , single
                  , ink (if active then foreground else muted)
                  ]
                    <> tinyText
                    <> [leading 18]
                )
                title
            ]
    removing = model.choosing == Just Removing
    removal =
      row
        ( [ keyed "remove"
          , hug
          , margin 16 0 0 0
          , padding 11 20 11 20
          , corner radius.card
          , gap 8
          , onTap (if removing then Remove name else Choose Removing)
          ]
            <> [fill danger | removing]
        )
        [ icon "trash" 20 (if removing then darkInk else muted) [keyed "icon"]
        , label
            ( [ keyed "text"
              , ink (if removing then darkInk else muted)
              ]
                <> captionText
            )
            (if removing then "Excluir mesmo" else "Excluir página")
        ]
    emojis =
      [ "📚"
      , "📖"
      , "📝"
      , "💡"
      , "🧠"
      , "🎯"
      , "⭐"
      , "🔥"
      , "💻"
      , "λ"
      , "🧮"
      , "📐"
      , "📊"
      , "🔬"
      , "🧪"
      , "🧬"
      , "🌱"
      , "🌎"
      , "🏛️"
      , "⚖️"
      , "🎨"
      , "🎵"
      , "💬"
      , "🚀"
      ]
