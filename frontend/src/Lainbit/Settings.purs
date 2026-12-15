module Lainbit.Settings
  ( Settings
  , Setting
  , Choice
  , Preview(..)
  , sections
  , value
  , load
  , save
  ) where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Either (hush)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Maybe (fromMaybe, isJust, maybe)
import Data.Nullable (toMaybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Browser (Thing, call, find, get, page, run, set, thing)
import Lainbit.Dom (store, stored)
import Lainbit.Stage as Stage

type Settings = Object String

data Preview = Label | Theme | Color | Font | Switch

derive instance Eq Preview

type Choice = { value :: String, label :: String }

type Setting = { key :: String, label :: String, preview :: Preview, standard :: String, choices :: Array Choice }

paint :: Settings -> Effect Unit
paint settings = do
  document <- get "document" page
  shown <- get "documentElement" document >>= get "dataset"
  forWithIndex_ (Object.delete "css" settings) \key chosen -> set key chosen shown
  found <- toMaybe <$> call "getElementById" [ thing "custom-css" ] document
  sheet <- maybe (newSheet document) pure found
  set "textContent" (fromMaybe "" (Object.lookup "css" settings)) sheet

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
  saved <- stored storageKey
  let settings = fromMaybe Object.empty (saved >>= \text -> hush (parseJson text >>= decodeJson))
  apply (withDefaults settings)
  pure settings

save :: Settings -> Effect Unit
save settings = do
  store storageKey (stringify (encodeJson settings))
  apply (withDefaults settings)

withDefaults :: Settings -> Settings
withDefaults settings = Object.union settings (Object.fromFoldable (map (\s -> Tuple s.key (value settings s)) (sections >>= _.settings)))

storageKey :: String
storageKey = "lainbit.settings"

sections :: Array { title :: String, settings :: Array Setting }
sections =
  [ { title: "Cores"
    , settings:
        [ { key: "theme"
          , label: "Tema"
          , preview: Theme, standard: "noite"
          , choices:
              [ choice "noite" "Noite"
              , choice "preto" "Preto"
              , choice "grafite" "Grafite"
              , choice "oceano" "Oceano"
              , choice "floresta" "Floresta"
              , choice "vinho" "Vinho"
              , choice "claro" "Claro"
              , choice "papel" "Papel"
              ]
          }
        , { key: "accent"
          , label: "Cor principal"
          , preview: Color, standard: "amarelo"
          , choices:
              [ choice "amarelo" "Amarelo"
              , choice "azul" "Azul"
              , choice "roxo" "Roxo"
              , choice "coral" "Coral"
              , choice "verde" "Verde"
              , choice "laranja" "Laranja"
              , choice "rosa" "Rosa"
              , choice "lima" "Lima"
              , choice "areia" "Areia"
              ]
          }
        ]
    }
  , { title: "Texto"
    , settings:
        [ { key: "titles", label: "Títulos", preview: Font, standard: "gabarito", choices: fonts }
        , { key: "body", label: "Texto", preview: Font, standard: "onest", choices: fonts }
        , { key: "size", label: "Tamanho", preview: Label, standard: "medio", choices: [ choice "pequeno" "Pequeno", choice "medio" "Médio", choice "grande" "Grande", choice "enorme" "Enorme" ] }
        , { key: "spacing", label: "Espaço entre linhas", preview: Label, standard: "normal", choices: [ choice "junto" "Junto", choice "normal" "Normal", choice "solto" "Solto" ] }
        ]
    }
  , { title: "Página"
    , settings:
        [ { key: "width", label: "Largura", preview: Label, standard: "normal", choices: [ choice "estreita" "Estreita", choice "normal" "Normal", choice "cheia" "Tela cheia" ] }
        , { key: "corners", label: "Cantos", preview: Label, standard: "redondos", choices: [ choice "redondos" "Redondos", choice "suaves" "Suaves", choice "retos" "Retos" ] }
        , { key: "bullets", label: "Marcador das linhas", preview: Label, standard: "nenhum", choices: [ choice "nenhum" "Nenhum", choice "ponto" "Ponto", choice "traco" "Traço" ] }
        , toggle "guides" "Linhas de nível"
        , { key: "dock", label: "Barra fixa de escrita", preview: Switch, standard: "nao", choices: [ choice "sim" "Mostrar", choice "nao" "Esconder" ] }
        ]
    }
  , { title: "Diário"
    , settings:
        [ { key: "foco", label: "O que você estuda", preview: Label, standard: "ambos", choices: [ choice "vestibular" "Vestibular", choice "computacao" "Computação", choice "ambos" "Os dois" ] }
        , { key: "start", label: "Abrir o app em", preview: Label, standard: "diario", choices: [ choice "diario" "Diário", choice "notas" "Páginas", choice "trilha" "Computação", choice "vestibular" "Vestibular" ] }
        , toggle "week" "Semana"
        , toggle "today" "Sugestão de estudo"
        , toggle "streak" "Dias seguidos"
        , toggle "art" "Urso"
        ]
    }
  ]
  where
  choice v label = { value: v, label }
  toggle key label = { key, label, preview: Switch, standard: "sim", choices: [ choice "sim" "Mostrar", choice "nao" "Esconder" ] }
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
