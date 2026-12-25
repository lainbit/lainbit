module Lainbit.Mobile.Screen.Drills.Subjects
  ( Look (..)
  , lookOf
  , retaking
  , mixing
  , propOf
  , titleOf
  , staged
  , Tile (..)
  , tileOf
  , tilesOf
  , goal
  , goalBar
  ) where

import Data.Text (Text)
import Data.Time.Calendar (Day)
import Lainbit.Drills
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (gridOf)
import Lainbit.Mobile.Tokens
import Lainbit.Questions (Answers)
import Lainbit.Roadmap (Slug, Topic (..))
import Lainbit.Study qualified as Study
import Native.View

data Look = Look
  { picture :: Text
  , hue :: Tone
  }

lookOf :: Slug -> Look
lookOf = \case
  "portugues-concursos" -> dressed "Portuguese" yellow
  "direito-administrativo" -> dressed "CivilService" blue
  "administracao-publica" -> dressed "Software" pink
  "direito-constitucional" -> dressed "History" orange
  "informatica-concursos" -> dressed "Foundations" lime
  "raciocinio-logico" -> dressed "Theory" purple
  "matematica-concursos" -> dressed "SchoolMath" green
  "redacao-concursos" -> dressed "Writing" coral
  "direito-civil" -> dressed "Courts" sand
  "processo-civil" -> dressed "calendar" blue
  "direito-penal" -> dressed "Police" coral
  "processo-penal" -> dressed "Networks" yellow
  "legislacao-penal-especial" -> dressed "flask" purple
  "direitos-humanos" -> dressed "Geography" pink
  "direito-do-trabalho" -> dressed "Career" green
  "processo-do-trabalho" -> dressed "clock" orange
  "direito-previdenciario" -> dressed "SocialSecurity" lime
  "direito-tributario" -> dressed "Revenue" sand
  "contabilidade-geral" -> dressed "Core" coral
  "estatistica-concursos" -> dressed "Mathematics" blue
  "matematica-financeira" -> dressed "Algorithms" lime
  "conhecimentos-bancarios" -> dressed "Banking" purple
  "vendas-negociacao" -> dressed "Society" green
  "didatica" -> dressed "Education" pink
  "psicologia-educacao" -> dressed "Intelligence" purple
  "curriculo-escolar" -> dressed "Languages" sand
  "legislacao-educacional" -> dressed "CivilService" lime
  "educacao-inclusiva" -> dressed "Society" coral
  "alfabetizacao-letramento" -> dressed "pencil" yellow
  "gestao-escolar" -> dressed "Systems" green
  _ -> dressed "CivilService" blue

retaking, mixing :: Look
retaking = dressed "pencil" coral
mixing = dressed "cards" purple

dressed :: Text -> Tone -> Look
dressed name hue = Look {picture = propOf name, hue}

propOf :: Text -> Text
propOf name = "props/" <> name <> ".webp"

titleOf :: Slug -> Text
titleOf slug = maybe slug (.title) (Study.topicAt slug)

staged :: [Attr msg] -> Look -> (Double, Double) -> Double -> View msg
staged attrs look (across, down) bottom =
  stack
    ([keyed "scene", fill look.hue.air] <> attrs)
    [ image [keyed "land", wide, tall, filledAt 0.5 1] ("scenery/" <> look.hue.scene <> "-thumb.webp")
    , image
        [keyed "prop", width across, height down, contain, place Middle End, margin 0 0 bottom 0]
        look.picture
    ]

data Tile = Tile
  { look :: Look
  , title :: Text
  , fact :: Text
  , deal :: Deal
  }

tileOf :: Slug -> Text -> Tile
tileOf slug fact = Tile {look = lookOf slug, title = titleOf slug, fact, deal = About slug}

tilesOf :: Bool -> [Tile] -> View Msg
tilesOf isMixed tiles =
  column
    [keyed "tiles", gap 22]
    ( [ tile
          "mixed"
          (130, 90)
          Tile
            { look = mixing {picture = drawing "cards"}
            , title = "Tudo misturado"
            , fact = "Deixe o ursinho sortear de todas as disciplinas"
            , deal = Anything
            }
      | isMixed
      ]
        <> [gridOf 2 12 22 [tile one.title (86, 78) one | one <- tiles]]
    )

tile :: Text -> (Double, Double) -> Tile -> View Msg
tile name side one =
  column
    [keyed name, grow, place Start Start, gap 10, onTap (Go (Drills (Just one.deal)))]
    [ staged [wide, height 104, corner 22] one.look side 14
    , column
        [keyed "words", padding 0 4 0 4, gap 2]
        [ label ([keyed "title", ink foreground] <> display 600 16 <> [leading 19.2]) one.title
        , label ([keyed "fact", ink muted] <> body 400 14 <> [leading 19.6]) one.fact
        ]
    ]

goal :: Day -> Answers -> View Msg
goal today answers =
  column
    [keyed "goal", gap 20]
    [ row
        [keyed "head", gap 16]
        [ column
            [keyed "words", grow, gap 4]
            [ label ([keyed "title", balance, ink foreground] <> headingText) title
            , label ([keyed "fact", ink muted] <> body 400 15 <> [leading 21]) fact
            ]
        , row
            [keyed "count", hug, gap 4, place Start End]
            [ label ([keyed "done", ink foreground, numeric, leading 40] <> display 700 40) (number done)
            , label
                ([keyed "of", ink muted, place Start End, margin 0 0 4 0] <> body 400 16)
                ("de " <> number dailyGoal)
            ]
        ]
    , gridOf 5 0 14 (zipWith seat [0 ..] (slotsOf results))
    ]
  where
    results = resultsOn today answers
    done = length results
    rights = length (filter id results)
    left = dailyGoal - done
    streak = streakOn today answers
    title
      | done == 0 = "Acorde os dez ursinhos de hoje"
      | left == 1 = "Falta só um ursinho"
      | left > 0 = "Faltam " <> number left <> " ursinhos"
      | otherwise = "Todos acordados, meta batida"
    fact
      | done == 0 && streak > 0 =
          several streak "dia seguido" "dias seguidos" <> ". Responda uma hoje para continuar."
      | done == 0 = "Cada questão que você responde acorda um."
      | otherwise =
          several rights "acerto" "acertos"
            <> " hoje"
            <> (if streak > 1 then ", " <> number streak <> " dias seguidos" else "")
    seat index result =
      stack
        [keyed (number index), grow, height 68]
        [ stack
            ([keyed "ring", place Middle Middle] <> circle 68 <> [stroke 2 accent | index == done])
            [ stack
                ([keyed "seat", place Middle Middle, fill (seatOf result)] <> circle 60)
                [ case result of
                    Just _ -> image [keyed "bit", width 56, height 60, contain, place Middle End] (drawing "bit")
                    Nothing -> mask "bear" 32 line [keyed "bear", place Middle Middle]
                ]
            ]
        ]
    seatOf = maybe panel (\right -> if right then green.tone else danger)

goalBar :: Day -> Answers -> View Msg
goalBar today answers =
  column
    [keyed "goal-bar", gap 6]
    [ row
        [keyed "words"]
        [ label
            ([keyed "name", grow, ink muted] <> body 500 13)
            (if done >= dailyGoal then "Meta de hoje batida" else "Meta de hoje")
        , label
            ([keyed "count", ink foreground, numeric] <> body 700 13)
            (number done <> " de " <> number dailyGoal)
        ]
    , row
        [keyed "bears", height 40, gap 6]
        [ mask "bear" 25 (colorOf result) [keyed (number index), place Middle Middle]
        | (index, result) <- zip [0 ..] (slotsOf results)
        ]
    ]
  where
    results = resultsOn today answers
    done = length results
    colorOf = maybe line (\right -> if right then rgb 0x4fbf93 else danger)

slotsOf :: [Bool] -> [Maybe Bool]
slotsOf results = take dailyGoal (map Just shown <> repeat Nothing)
  where
    shown = drop (length results - dailyGoal) results
