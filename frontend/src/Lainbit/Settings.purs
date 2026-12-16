module Lainbit.Settings
  ( Settings
  , Section
  , Setting
  , Choice
  , Preview(..)
  , Start(..)
  , start
  , focus
  , withFocus
  , pace
  , withPace
  , css
  , withCss
  , sections
  , value
  , load
  , save
  ) where

import Prelude hiding (apply)

import Data.Array as Array
import Data.Int as Int
import Data.FoldableWithIndex (forWithIndex_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Nullable (toMaybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Focus (Focus)
import Lainbit.Focus as Focus
import Lainbit.Browser (Thing, call, find, get, page, run, set, thing)
import Lainbit.Storage as Storage
import Lainbit.Language (isBrazilian)
import Lainbit.Language as Language
import Lainbit.Stage as Stage
import Lainbit.Words.Settings (words)

type Settings = Object String

data Preview = Label | Theme | Color | Font | Speech | Switch

derive instance Eq Preview

type Choice = { value :: String, label :: String }

type Section = { id :: String, title :: String, settings :: Array Setting }

type Setting = { key :: String, label :: String, preview :: Preview, standard :: String, choices :: Array Choice }

paint :: Settings -> Effect Unit
paint settings = do
  document <- get "document" page
  shown <- get "documentElement" document >>= get "dataset"
  forWithIndex_ (Object.delete cssKey settings) \key chosen -> set key chosen shown
  found <- toMaybe <$> call "getElementById" [ thing "custom-css" ] document
  sheet <- maybe (newSheet document) pure found
  set "textContent" (css settings) sheet

newSheet :: Thing -> Effect Thing
newSheet document = do
  sheet <- call "createElement" [ thing "style" ] document
  set "id" "custom-css" sheet
  get "head" document >>= run "append" [ sheet ]
  pure sheet

changesColors :: Settings -> Effect Boolean
changesColors settings = do
  shown <- get "document" page >>= get "documentElement" >>= get "dataset"
  theme <- find "theme" shown
  accent <- find "accent" shown
  pure (isJust theme && (theme /= Object.lookup "theme" settings || accent /= Object.lookup "accent" settings))

apply :: Settings -> Effect Unit
apply settings = do
  recolored <- changesColors settings
  (if recolored then Stage.repaint else identity) (paint settings)

value :: Settings -> Setting -> String
value settings setting = fromMaybe setting.standard (Object.lookup setting.key settings)

load :: Effect Settings
load = do
  settings <- fromMaybe Object.empty <$> Storage.read Language.settingsKey
  apply (withDefaults settings)
  pure settings

save :: Settings -> Effect Unit
save settings = do
  Storage.write Language.settingsKey settings
  apply (withDefaults settings)
  Language.follow

withDefaults :: Settings -> Settings
withDefaults settings = Object.union settings (Object.fromFoldable (map (\s -> Tuple s.key (value settings s)) (sections >>= _.settings)))


sections :: Array Section
sections =
  [ { id: "colors"
    , title: words.sections.colors
    , settings:
        [ { key: "theme"
          , label: words.theme
          , preview: Theme, standard: "noite"
          , choices:
              [ choice "noite" words.themes.noite
              , choice "preto" words.themes.preto
              , choice "grafite" words.themes.grafite
              , choice "oceano" words.themes.oceano
              , choice "floresta" words.themes.floresta
              , choice "vinho" words.themes.vinho
              , choice "claro" words.themes.claro
              , choice "papel" words.themes.papel
              ]
          }
        , { key: "accent"
          , label: words.accent
          , preview: Color, standard: "amarelo"
          , choices:
              [ choice "amarelo" words.accents.amarelo
              , choice "azul" words.accents.azul
              , choice "roxo" words.accents.roxo
              , choice "coral" words.accents.coral
              , choice "verde" words.accents.verde
              , choice "laranja" words.accents.laranja
              , choice "rosa" words.accents.rosa
              , choice "lima" words.accents.lima
              , choice "areia" words.accents.areia
              ]
          }
        ]
    }
  , { id: "text"
    , title: words.sections.text
    , settings:
        [ { key: "language", label: words.language, preview: Speech, standard: Language.code, choices: [ choice "pt" "Português", choice "en" "English" ] }
        , { key: "titles", label: words.titles, preview: Font, standard: "gabarito", choices: fonts }
        , { key: "body", label: words.body, preview: Font, standard: "onest", choices: fonts }
        , { key: "size", label: words.size, preview: Label, standard: "medio", choices: [ choice "pequeno" words.sizes.small, choice "medio" words.sizes.medium, choice "grande" words.sizes.large, choice "enorme" words.sizes.huge ] }
        , { key: "spacing", label: words.spacing, preview: Label, standard: "normal", choices: [ choice "junto" words.spacings.tight, choice "normal" words.spacings.normal, choice "solto" words.spacings.loose ] }
        ]
    }
  , { id: "page"
    , title: words.sections.page
    , settings:
        [ { key: "width", label: words.width, preview: Label, standard: "normal", choices: [ choice "estreita" words.widths.narrow, choice "normal" words.widths.normal, choice "cheia" words.widths.full ] }
        , { key: "corners", label: words.corners, preview: Label, standard: "redondos", choices: [ choice "redondos" words.cornerShapes.round, choice "suaves" words.cornerShapes.soft, choice "retos" words.cornerShapes.square ] }
        , { key: "bullets", label: words.bullets, preview: Label, standard: "nenhum", choices: [ choice "nenhum" words.bulletShapes.none, choice "ponto" words.bulletShapes.dot, choice "traco" words.bulletShapes.dash ] }
        , toggle "guides" words.guides
        , { key: "dock", label: words.dock, preview: Switch, standard: "nao", choices: [ choice "sim" words.show, choice "nao" words.hide ] }
        ]
    }
  , { id: "journal"
    , title: words.sections.journal
    , settings: Array.catMaybes
        [ brazilian { key: "focus", label: words.focus, preview: Label, standard: "exam", choices: [ choice "exam" words.focusChoices.exam, choice "computing" words.focusChoices.computing, choice "both" words.focusChoices.both ] }
        , Just { key: "start", label: words.start, preview: Label, standard: "diario", choices: [ choice "diario" words.startChoices.journal, choice "notas" words.startChoices.pages, choice "trilha" words.startChoices.computing ] <> (if isBrazilian then [ choice "vestibular" words.startChoices.exam ] else []) }
        , Just (toggle "week" words.week)
        , Just (toggle "today" words.today)
        , Just (toggle "streak" words.streak)
        , Just (toggle "art" words.art)
        ]
    }
  ]
  where
  choice v label = { value: v, label }
  toggle key label = { key, label, preview: Switch, standard: "sim", choices: [ choice "sim" words.show, choice "nao" words.hide ] }
  brazilian setting = if isBrazilian then Just setting else Nothing
  fonts =
    [ choice "gabarito" "Gabarito"
    , choice "figtree" "Figtree"
    , choice "onest" "Onest"
    , choice "manrope" "Manrope"
    , choice "nunito" "Nunito"
    , choice "lexend" "Lexend"
    , choice "space" "Grotesk"
    , choice "mono" "Mono"
    ]

data Start = StartJournal | StartPages | StartPath | StartExam

start :: Settings -> Maybe Start
start settings = case Object.lookup "start" settings of
  Just "diario" -> Just StartJournal
  Just "notas" -> Just StartPages
  Just "trilha" -> Just StartPath
  Just "vestibular" -> Just StartExam
  _ -> Nothing

focus :: Settings -> Maybe Focus
focus settings = Object.lookup Focus.settingKey settings >>= Focus.decode

withFocus :: Focus -> Settings -> Settings
withFocus chosen = Object.insert Focus.settingKey (Focus.encode chosen)

pace :: Settings -> Int
pace settings = fromMaybe 5 (Object.lookup "ritmo" settings >>= Int.fromString)

withPace :: Int -> Settings -> Settings
withPace hours = Object.insert "ritmo" (show hours)

css :: Settings -> String
css settings = fromMaybe "" (Object.lookup cssKey settings)

withCss :: String -> Settings -> Settings
withCss = Object.insert cssKey

cssKey :: String
cssKey = "css"
