module Lainbit.Mobile.Screen.Exam.Anatomy
  ( anatomy
  ) where

import Data.Char (isAsciiLower)
import Data.Maybe (isJust, isNothing, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Body
import Lainbit.Hunt
import Lainbit.Mobile.Exploring
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model hiding (Atlas, Back)
import Lainbit.Mobile.Pieces (gridOf)
import Lainbit.Mobile.Screen.Exam.Anatomy.Pieces
import Lainbit.Mobile.Screen.Exam.Anatomy.Systems (systems)
import Lainbit.Mobile.Screen.Exam.Desk hiding (counted)
import Lainbit.Mobile.Tokens
import Lainbit.Search (simplify)
import Native.Runtime (Window (..))
import Native.View hiding (Place)

anatomy :: Model -> View Msg
anatomy model =
  column
    [keyed "anatomy", padding 0 0 120 0]
    [ opening
        lime
        "art/Biology.webp"
        Nothing
        "Corpo humano"
        "Aprenda onde fica cada região e cada músculo."
        []
    , strip Anatomy
    , column
        [keyed "sheet", margin 0 gutter 0 gutter, gap 14]
        ( segments now.isAtlas
            : (if now.isAtlas then [figures model paints, card (panelOf now paints)] else systems model paints)
              <> [essential, credit]
        )
    ]
  where
    now = model.exploring
    paints = paintsOf model
    card = column [keyed "card", padding 20 20 20 20, gap 14, corner 24, fill panel]
    essential =
      row
        [ keyed "essential"
        , padding 12 16 12 18
        , gap 12
        , corner radius.bar
        , fill panel
        , onTap (Explore Essential)
        ]
        [ label ([keyed "text", grow, ink foreground] <> body 600 14) "Só o essencial para o vestibular"
        , stack
            [ keyed "track"
            , width 46
            , height 28
            , corner radius.block
            , fill (if now.onlyEssential then accent else raised)
            ]
            [ column
                ( circle 20
                    <> [ keyed "knob"
                       , place Start Middle
                       , margin 0 0 0 (if now.onlyEssential then 22 else 4)
                       , fill (if now.onlyEssential then darkInk else muted)
                       ]
                )
                []
            ]
        ]
    credit =
      label
        ( [ keyed "credit"
          , ink muted
          , onTap (Visit "https://dbarchive.biosciencedbc.jp/en/bodyparts3d/lic.html")
          ]
            <> body 400 12
            <> [leading 17]
        )
        "Modelos de BodyParts3D, © The Database Center for Life Science, licença CC BY 4.0, simplificados."

segments :: Bool -> View Msg
segments isAtlas =
  row
    [keyed "segments", padding 4 4 4 4, gap 4, corner radius.card, fill panel]
    [segment True "Regiões", segment False "Sistemas e órgãos"]
  where
    segment wanted name =
      label
        ( [ keyed name
          , grow
          , centered
          , single
          , padding 10 8 10 8
          , corner radius.control
          , ink (if wanted == isAtlas then foreground else muted)
          , onTap (Explore (Atlas wanted))
          ]
            <> [fill raised | wanted == isAtlas]
            <> body 600 15
        )
        name

figures :: Model -> Paints -> View Msg
figures model paints =
  column
    [keyed "figures", padding 12 8 12 8, gap 10, corner 24, fill panel]
    [ guide now paints
    , row [keyed "sides", gap 4] [figure Front "Frente", figure Back "Costas"]
    ]
  where
    now = model.exploring
    across = (model.window.across - 2 * gutter - 20) / 2
    scale = across / fst figureSize
    judged = now.hunt >>= \hunt -> (hunt.asked,) <$> hunt.answer
    figure side name =
      column
        [keyed name, width across, gap 6]
        [ stack
            [ keyed "body"
            , width across
            , height (snd figureSize * scale)
            , onTapAt (\at -> Explore (Touch side (at.fromLeft / scale, at.fromTop / scale)))
            ]
            ( [layer (sideName side) paints.hide []]
                <> [layer (zone key) color [] | (key, color) <- zones, isDrawn side key]
                <> [ layer
                       (sideName side <> (if now.onlyEssential then "-main" else "-all"))
                       paints.flesh
                       [alpha dimness]
                   ]
                <> [layer (muscleOn name') paints.glow [] | name' <- lit, isShown side name']
            )
        , label ([keyed "side", centered, ink muted] <> body 600 13) name
        ]
      where
        zone key = sideName side <> "-" <> key
        muscleOn name' = sideName side <> "-m-" <> slug name'
    zones = case judged of
      Just (asked, answer) -> [(answer, paints.mistaken) | answer /= asked] <> [(asked, paints.certain)]
      Nothing -> [(key, if null lit then paints.glow else paints.near) | key <- maybeToList now.area]
    lit
      | isJust now.hunt = []
      | Just muscle <- now.muscle = [brief muscle]
      | otherwise = maybe [] (map brief . musclesOf now.onlyEssential) (now.area >>= regionNamed)
    dimness
      | isJust judged = 0.12
      | null lit && isNothing now.area = 1
      | otherwise = 0.45
    isDrawn side key = any ((== key) . fst) (maybe [] (.areas) (figureOn side))
    isShown side name = any ((== name) . fst) (maybe [] musclesOn (figureOn side))
    musclesOn found = found.muscles
    figureOn side = (if side == Front then (.front) else (.back)) <$> now.shapes
    layer name color attrs =
      sketch
        ([keyed name, wide, tall, contain, tint color] <> attrs)
        ("body/" <> name <> ".png")

guide :: Exploring -> Paints -> View Msg
guide now paints =
  row
    ( [keyed (if isJust now.hunt then "asking" else "guide"), height 58, padding 0 8 0 10, gap 10]
        <> [reveal | isJust now.hunt]
    )
    (words' : maybeToList (now.hunt >>= onward))
  where
    words' = case now.hunt of
      Just hunt -> case hunt.answer of
        Nothing -> line' foreground ("Toque em: " <> nameOf hunt.asked)
        Just answer
          | answer == hunt.asked -> line' paints.certain ("Certo! " <> nameOf hunt.asked)
          | otherwise -> line' paints.mistaken ("Você tocou em " <> nameOf answer)
      Nothing -> case (now.muscle, now.area) of
        (Just muscle, _) -> line' foreground muscle
        (_, Just area) -> line' foreground (nameOf area)
        _ -> label ([keyed "words", grow, ink muted] <> body 500 15) "Toque em uma região ou em um músculo"
    line' color = label ([keyed "words", grow, ink color, leading 23] <> display 700 20)
    onward hunt
      | isNothing hunt.answer = Nothing
      | isOver hunt = Just (pressable "summary" "Ver resumo" accent darkInk (Explore Summarize))
      | otherwise = Just (pressable "next" "Próxima" accent darkInk (Explore Another))

sideName :: Side -> Text
sideName = \case
  Front -> "front"
  Back -> "back"

slug :: Text -> Text
slug = T.intercalate "-" . T.words . T.map (\c -> if isAsciiLower c then c else ' ') . simplify

panelOf :: Exploring -> Paints -> [View Msg]
panelOf now paints
  | Just hunt <- now.hunt = hunting hunt paints
  | Just done <- now.summary =
      recap
        done
        [(region.name, Explore (Area (Just key))) | key <- done.missed, Just region <- [regionNamed key]]
        (Explore Seek)
        (Explore Leave)
  | Just region <- now.area >>= regionNamed = regionCard now paints region
  | Just muscle <- now.muscle = [back', heading muscle]
  | otherwise = browsing now paints

back' :: View Msg
back' =
  label
    ([keyed "back", hug, ink muted, padding 4 0 4 0, onTap (Explore (Area Nothing))] <> body 600 14)
    "Todas as regiões"

regionCard :: Exploring -> Paints -> Region -> [View Msg]
regionCard now paints region =
  [ back'
  , row
      [keyed "title", gap 14]
      [ thumb
          (sideName side <> "-small")
          (Just (sideName side <> "-" <> region.key <> "-small"))
          paints
          45
          112
      , label
          ([keyed "heading", grow, balance, ink foreground, tracking (-0.01), leading 30] <> display 700 26)
          region.name
      ]
  , told region.place
  ]
    <> [listing "Músculos" (map muscleTag muscles) | not (null muscles)]
    <> [listing "Ossos" (map boneTag bones) | not (null bones)]
  where
    side = if region.isBehind then Back else Front
    muscles = musclesOf now.onlyEssential region
    bones = bonesOf now.onlyEssential region
    muscleTag name =
      let isActive = fmap brief now.muscle == Just (brief name)
       in tag name [onTap (Explore (Muscle name))] (if isActive then darkInk else foreground) $
            if isActive then [fill paints.glow, stroke 2 paints.glow] else [stroke 2 line]
    boneTag name = tag name [] foreground [dashed 2 line]

listing :: Text -> [View Msg] -> View Msg
listing name tags =
  column
    [keyed name, gap 8]
    [ label ([keyed "name", ink muted] <> body 600 14) name
    , flow [keyed "tags", margin 0 (-6) (-6) 0, gap 6] tags
    ]

thumb :: Text -> Maybe Text -> Paints -> Double -> Double -> View Msg
thumb base lit paints across down =
  stack
    [keyed "thumb", width across, height down]
    ( sketch [keyed "base", wide, tall, contain, tint paints.flesh] ("body/" <> base <> ".png")
        : [ sketch [keyed name, wide, tall, contain, tint paints.glow] ("body/" <> name <> ".png")
          | name <- maybeToList lit
          ]
    )

browsing :: Exploring -> Paints -> [View Msg]
browsing now paints =
  [ field
      ( [ keyed "search"
        , padding 12 16 12 16
        , corner radius.block
        , stroke 2 line
        , ink foreground
        , tint accent
        , hint "Buscar região ou músculo"
        , onType (const . Explore . Look)
        ]
          <> body 400 16
      )
      now.query
  ]
    <> [gridOf 4 6 6 (map part [minBound .. maxBound]) | isAll]
    <> [column [keyed "rows", gap 2] (map line' found)]
    <> [counted "Nada com esse nome." | null found]
    <> [pressable "train" "Treinar onde fica" accent darkInk (Explore Seek)]
  where
    isAll = T.null (T.strip now.query)
    found
      | isAll = filter ((== now.group) . (.group)) (offered now.onlyEssential)
      | otherwise = filter (matching now.query) (offered now.onlyEssential)
    part group =
      column
        ( [ keyed (groupName group)
          , grow
          , padding 10 4 8 4
          , gap 6
          , corner radius.card
          , onTap (Explore (Among group))
          ]
            <> if group == now.group then [fill paints.near, stroke 2 paints.glow] else [fill raised]
        )
        [ stack
            [keyed "figure", height 74]
            [ column
                [keyed "inside", hug, place Middle Middle]
                [thumb "front-small" (Just (groupPicture group)) paints 30 74]
            ]
        , label ([keyed "name", centered, single, ink foreground] <> body 600 13) (groupName group)
        ]
    line' region =
      row
        [ keyed region.key
        , padding 10 12 10 12
        , gap 12
        , corner radius.control
        , onTap (Explore (Area (Just region.key)))
        ]
        [ label ([keyed "name", grow, ink foreground] <> body 600 16) region.name
        , label ([keyed "side", ink muted] <> body 500 13) (if region.isBehind then "costas" else "frente")
        ]

groupName, groupPicture :: Group -> Text
groupName = \case
  Head -> "Cabeça"
  Trunk -> "Tronco"
  Arm -> "Braço"
  Leg -> "Perna"
groupPicture = \case
  Head -> "group-head"
  Trunk -> "group-trunk"
  Arm -> "group-arm"
  Leg -> "group-leg"

hunting :: Hunt -> Paints -> [View Msg]
hunting hunt paints =
  [scored hunt]
    <> [ verdict paints (answer == hunt.asked) $
           if answer == hunt.asked
             then nameOf hunt.asked <> " está em verde."
             else "O certo está em verde. Em vermelho está " <> nameOf answer <> ", onde você tocou."
       | Just answer <- [hunt.answer]
       ]
    <> [told "Vale tanto a figura da frente quanto a de costas." | isNothing hunt.answer]
    <> [pressable "leave" "Encerrar treino" raised foreground (Explore Leave)]

nameOf :: Text -> Text
nameOf key = maybe key (.name) (regionNamed key)
