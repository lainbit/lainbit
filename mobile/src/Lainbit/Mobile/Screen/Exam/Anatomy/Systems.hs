module Lainbit.Mobile.Screen.Exam.Anatomy.Systems
  ( systems
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Dissection hiding (Step (..))
import Lainbit.Dissection qualified as Dissection
import Lainbit.Hunt
import Lainbit.Mobile.Exploring (Exploring (..), Step (Dissect))
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (gridOf)
import Lainbit.Mobile.Screen.Exam.Anatomy.Pieces
import Lainbit.Mobile.Tokens
import Lainbit.Organs
import Native.Runtime (Window (..))
import Native.View

systems :: Model -> Paints -> [View Msg]
systems model paints =
  [ column
      [keyed "exhibit", padding 12 12 12 12, gap 8, corner 24, fill panel]
      [ caption now
      , sculpture
          [keyed "figure", wide, height tallness, onPoint (dissect . Dissection.Point)]
          (exhibitOf paints (sightOf essential (across / tallness) now))
      ]
  , column
      [keyed "card", padding 20 20 20 20, gap 14, corner 24, fill panel]
      (panelOf essential now paints)
  , gridOf 2 6 6 (map (layerButton now) layers)
  ]
  where
    now = model.exploring.dissection
    essential = model.exploring.onlyEssential
    across = model.window.across - 2 * gutter - 24
    tallness = 400

dissect :: Dissection.Step -> Msg
dissect = Explore . Dissect

caption :: Dissection -> View Msg
caption now =
  row
    ( [keyed (if isJust now.trial then "asking" else "guide"), height 50, padding 0 4 0 6, gap 10]
        <> [reveal | isJust now.trial]
    )
    (words' : maybeToList onward)
  where
    words' = case now.trial of
      Just quiz
        | quiz.isNaming -> strong "Que parte está acesa?"
        | otherwise -> strong ("Toque em: " <> nameOf quiz.chase.asked)
      Nothing -> case (stopOf now, now.picked >>= partNamed now) of
        (Just stop, _) -> strong stop.title
        (_, Just part) -> strong part.name
        _ ->
          label ([keyed "words", grow, ink muted] <> body 500 15) "Gire arrastando, aproxime com dois dedos"
    strong = label ([keyed "words", grow, ink foreground, leading 23] <> display 700 20)
    onward = do
      quiz <- now.trial
      _ <- quiz.chase.answer
      pure $
        if isOver quiz.chase
          then pressable "summary" "Ver resumo" accent darkInk (dissect Dissection.Summarize)
          else pressable "next" "Próxima" accent darkInk (dissect Dissection.Another)

nameOf :: Text -> Text
nameOf key = maybe key (.name) (spotOf key)

panelOf :: Bool -> Dissection -> Paints -> [View Msg]
panelOf essential now paints
  | Just quiz <- now.trial = training quiz paints
  | Just done <- now.summary =
      recap
        done
        [(spot.name, dissect (Dissection.Find spot.key)) | spot <- mapMaybe spotOf done.missed]
        (dissect Dissection.Ask)
        (dissect Dissection.Leave)
  | Just index <- now.at, Just stop <- stopOf now = walking index stop
  | Just part <- now.picked >>= partNamed now = described now part
  | otherwise =
      [ heading "Toque em uma parte"
      , told "Escolha abaixo os sistemas que aparecem na figura."
      , buttons $
          [ pressable "train" "Treinar nomes" accent darkInk (dissect Dissection.Ask)
          | length (poolOf essential now) >= 4
          ]
            <> [pressable "food" "Seguir o alimento" raised foreground (dissect (Dissection.Stand (Just 0)))]
      ]

buttons :: [View Msg] -> View Msg
buttons = flow [keyed "actions", margin 0 (-8) (-8) 0, gap 8]

described :: Dissection -> Part -> [View Msg]
described now part =
  heading part.name
    : concat
      [ [ told organ.does
        , label ([keyed "fails", ink muted] <> body 600 14) "E se falhar?"
        , told organ.fails
        ]
      | Just organ <- [organOf part.kind]
      ]
      <> [ buttons
             [ pressable
                 "alone"
                 (if now.isAlone then "Mostrar o corpo" else "Isolar")
                 accent
                 darkInk
                 (dissect Dissection.Alone)
             , pressable "all" "Ver tudo" raised foreground (dissect Dissection.Leave)
             ]
         ]

walking :: Int -> Stop -> [View Msg]
walking index stop =
  [ counted ("Passo " <> number (index + 1) <> " de " <> number (length journey))
  , heading stop.title
  , told stop.told
  , buttons $
      [pressable "before" "Voltar" raised foreground (to (index - 1)) | index > 0]
        <> [pressable "after" "Próximo" accent darkInk (to (index + 1)) | index + 1 < length journey]
        <> [pressable "leave" "Encerrar" raised foreground (dissect Dissection.Leave)]
  ]
  where
    to = dissect . Dissection.Stand . Just

training :: Quiz -> Paints -> [View Msg]
training quiz paints =
  [scored hunt]
    <> [ verdict paints (answer == hunt.asked) $
           if answer == hunt.asked
             then nameOf hunt.asked <> " está em verde."
             else
               "O certo é "
                 <> nameOf hunt.asked
                 <> ", em verde. Em vermelho está "
                 <> nameOf answer
                 <> ", que você marcou."
       | Just answer <- [hunt.answer]
       ]
    <> [column [keyed "options", gap 8] (map option quiz.options) | quiz.isNaming]
    <> [told "Gire o corpo se a parte não estiver à vista." | not quiz.isNaming, isNothing hunt.answer]
    <> [pressable "leave" "Encerrar treino" raised foreground (dissect Dissection.Leave)]
  where
    hunt = quiz.chase
    option name =
      row
        ( [keyed name, padding 12 14 12 14, gap 10, corner 14]
            <> lookFor name
            <> [onTap (dissect (Dissection.Reply name)) | isNothing hunt.answer]
        )
        ( label ([keyed "name", grow, ink (frontFor name)] <> body 600 16) name
            : [label ([keyed "mark", ink paints.onVerdict] <> body 700 16) mark | Just mark <- [markFor name]]
        )
    isRight name = name == nameOf hunt.asked
    isAnswer name = Just name == fmap nameOf hunt.answer
    markFor :: Text -> Maybe Text
    markFor name
      | isNothing hunt.answer = Nothing
      | isRight name = Just "✓"
      | isAnswer name = Just "✕"
      | otherwise = Nothing
    frontFor name = maybe foreground (const paints.onVerdict) (markFor name)
    lookFor name
      | isNothing hunt.answer = [stroke 2 line]
      | isRight name = [fill paints.certain, stroke 2 paints.certain]
      | isAnswer name = [fill paints.mistaken, stroke 2 paints.mistaken]
      | otherwise = [stroke 2 line, alpha 0.45]

layerButton :: Dissection -> Layer -> View Msg
layerButton now layer =
  row
    [ keyed layer.system
    , grow
    , padding 10 12 10 12
    , gap 10
    , corner 14
    , fill panel
    , stroke 2 (if isShown then dot else panel)
    , onTap (dissect (Dissection.Toggle layer.system))
    ]
    [ column ([keyed "dot", stroke 3 dot, fill (if isShown then dot else panel)] <> circle 14) []
    , label ([keyed "name", grow, ink foreground] <> body 600 14) layer.name
    ]
  where
    isShown = layer.system `elem` now.shown
    dot = Map.findWithDefault muted layer.system dots

exhibitOf :: Paints -> Sight -> Exhibit
exhibitOf paints sight =
  Exhibit
    { meshes = map mesh sight.parts
    , facing = sight.middle
    , away = sight.distance
    , backdrop = panel
    }
  where
    mesh (system, part, look) =
      Mesh
        { title = part.id
        , source =
            ("anatomy/" <> system <> ".bin", part.positions, part.vertices, part.indices, part.triangles)
        , lowest = part.low
        , grain = part.step
        , paint = faded (tintOf look part) (opacityOf look part)
        , glow = glowOf look part
        , isTouchable = system /= "body"
        }
    tintOf look part = case look of
      Right' -> paints.certain
      Wrong -> paints.mistaken
      _ -> Map.findWithDefault muted part.kind kinds
    opacityOf look part = case look of
      Faint -> min 0.09 (usual part)
      Plain -> usual part
      Lit -> usual part
      _ -> max 0.85 (usual part)
    usual part
      | part.kind == "skin" = 0.1
      | "_lung" `T.isSuffixOf` part.kind = 0.45
      | otherwise = 1
    glowOf look part = case look of
      Lit | part.kind `elem` ["bone", "muscle"] -> faded' 0.55 (rgb 0xf0602a)
      Lit -> faded' 0.22 (tintOf look part)
      _ -> rgb 0
    faded' share color = Over (faded color share) (rgb 0)

dots, kinds :: Map Text Color
dots =
  Map.fromList
    [ ("body", rgb 0xd9a184)
    , ("skeletal", rgb 0xb9ad8c)
    , ("muscular", rgb 0xb5483f)
    , ("digestive", rgb 0xf2a65a)
    , ("respiratory", rgb 0xe79ab0)
    , ("circulatory", rgb 0xe2414f)
    , ("urinary", rgb 0x4ab8a0)
    , ("nervous", rgb 0xe0ac2b)
    , ("endocrine", rgb 0x7ac74f)
    , ("reproductive", rgb 0x9b7bd6)
    ]
kinds =
  Map.fromList
    [ ("mouth", rgb 0xf28b9b)
    , ("esophagus", rgb 0xf2a65a)
    , ("stomach", rgb 0xf2c14e)
    , ("liver", rgb 0xb4533c)
    , ("gallbladder", rgb 0x7ac74f)
    , ("pancreas", rgb 0xf7d9a0)
    , ("small_intestine", rgb 0xef8f7a)
    , ("large_intestine", rgb 0xc97ba8)
    , ("heart", rgb 0xe2414f)
    , ("arteries", rgb 0xd9363e)
    , ("veins", rgb 0x4a78d6)
    , ("airways", rgb 0x8fd0e8)
    , ("right_lung", rgb 0xe79ab0)
    , ("left_lung", rgb 0xe79ab0)
    , ("diaphragm", rgb 0xb9705f)
    , ("bone", rgb 0xe9e2cf)
    , ("muscle", rgb 0xb5483f)
    , ("frontal_lobe", rgb 0xef8f7a)
    , ("motor_cortex", rgb 0xd9363e)
    , ("sensory_cortex", rgb 0x4a78d6)
    , ("parietal_lobe", rgb 0xf2c14e)
    , ("temporal_lobe", rgb 0x7ac74f)
    , ("occipital_lobe", rgb 0xc97ba8)
    , ("cerebellum", rgb 0xf2a65a)
    , ("midbrain", rgb 0x8fd0e8)
    , ("pons", rgb 0xf7d9a0)
    , ("medulla", rgb 0xb9705f)
    , ("hypothalamus", rgb 0x9ccf4a)
    , ("hippocampus", rgb 0x7b6fd6)
    , ("pituitary", rgb 0xe2414f)
    , ("pineal", rgb 0x4ab8a0)
    , ("thymus", rgb 0xf7d9a0)
    , ("adrenals", rgb 0xf2c14e)
    , ("testes", rgb 0xe79ab0)
    , ("epididymis", rgb 0xc97ba8)
    , ("deferent", rgb 0x8fd0e8)
    , ("seminal", rgb 0x9ccf4a)
    , ("prostate", rgb 0xf2a65a)
    , ("right_kidney", rgb 0xa8503f)
    , ("left_kidney", rgb 0xa8503f)
    , ("bladder", rgb 0xf0cf6a)
    , ("ureters", rgb 0xf0cf6a)
    , ("skin", rgb 0xd8b4a0)
    ]
