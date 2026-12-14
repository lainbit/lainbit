module Lainbit.Copy.Files (Note, Source, File, files, fullCopy) where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String
  ( Pattern(..)
  , Replacement(..)
  , joinWith
  , replaceAll
  , split
  , stripPrefix
  , stripSuffix
  , toLower
  , trim
  )
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Lainbit.Copy.FileName (Wanted)
import Lainbit.Copy.FileName as FileName
import Lainbit.Copy.Markdown as Markdown
import Lainbit.Exam (Essay)
import Lainbit.Exam.Days (Day)
import Lainbit.Exam.Days as Days
import Lainbit.Exam.Themes (steps)
import Lainbit.Properties as Properties
import Lainbit.Types (Block)

type Note = { name :: String, blocks :: Array Block }

type Source = { notes :: Array Note, essays :: Array Essay, backup :: String }

type File = { path :: String, text :: String }

type Draft = { wanted :: Wanted, write :: (String -> String) -> String }

type Family = Map String { name :: String, parent :: Maybe String }

files :: String -> Source -> Array File
files day { notes, essays, backup } =
  Array.concat
    [ [ { path: "LEIA-ME.txt", text: guide day } ]
    , Array.zipWith written drafts paths
    , [ { path: fullCopy, text: backup } ]
    ]
  where
  family = Map.fromFoldable (map member notes)
  member note = Tuple (keyOf note.name) { name: note.name, parent: parentOf note }
  drafts = map (noteDraft family) notes <> map essayDraft essays
  paths = FileName.place (map _.wanted drafts)
  homes = Map.fromFoldable (Array.zipWith (\note path -> Tuple (keyOf note.name) path) notes paths)
  written draft path = { path, text: draft.write (linkTo homes) }

fullCopy :: String
fullCopy = "copia-completa.json"

keyOf :: String -> String
keyOf = toLower <<< trim

parentOf :: Note -> Maybe String
parentOf note = do
  { text } <- Array.head note.blocks
  inside <- Properties.fromText text >>= Object.lookup "dentro"
  keyOf <$> (stripPrefix (Pattern "[[") inside >>= stripSuffix (Pattern "]]"))

above :: Family -> String -> Array String
above family name = go [ keyOf name ] (keyOf name)
  where
  go seen key = fromMaybe [] do
    { parent } <- Map.lookup key family
    next <- parent
    found <- if Array.elem next seen then Nothing else Map.lookup next family
    pure (go (Array.snoc seen next) next <> [ found.name ])

linkTo :: Map String String -> String -> String
linkTo homes name = fromMaybe name do
  path <- Map.lookup (keyOf name) homes >>= stripSuffix (Pattern ".md")
  leaf <- Array.last (split (Pattern "/") path)
  pure case stripSuffix (Pattern ("/" <> keyOf name)) (keyOf path) of
    Just _ -> name
    Nothing -> leaf <> "|" <> name

noteDraft :: Family -> Note -> Draft
noteDraft family { name, blocks } = case dayOf name of
  Just day ->
    { wanted: { root: "Diário", folders: [], name }
    , write: \retarget -> Markdown.document retarget { title: dayTitle day, icon: Nothing } blocks
    }
  Nothing ->
    { wanted: { root: "Páginas", folders: above family name, name }
    , write: \retarget -> Markdown.document retarget { title: name, icon } blocks
    }
  where
  dayTitle day = Days.weekdayName (Days.weekdayOf day) <> ", " <> dated day
  icon = Array.head blocks >>= (Properties.fromText <<< _.text) >>= Object.lookup "icone"

essayDraft :: Essay -> Draft
essayDraft essay =
  { wanted: { root: "Redações", folders: [], name }
  , write: const (joinWith "\n\n" ([ "# " <> essay.theme, situation, body ] <> plan) <> "\n")
  }
  where
  name = essay.day <> " " <> replaceAll (Pattern "/") (Replacement "-") essay.theme
  body = if isEmpty essay.text then "Ainda sem texto." else essay.text
  isEmpty text = trim text == ""

  situation = case essay.finished >>= dayOf of
    Just day -> "Terminada em " <> dated day
    Nothing -> "Rascunho" <> maybeDay (dayOf essay.day)
  maybeDay = case _ of
    Just day -> " de " <> dated day
    Nothing -> ""

  ideas = Array.zipWith (\{ title } answer -> { title, answer }) (steps essay.exam) essay.answers
  answered = Array.filter (\{ answer } -> not (isEmpty answer)) ideas
  plan = if Array.null answered then [] else [ "## Ideias" ] <> Array.concatMap idea answered
  idea { title, answer } = [ "**" <> title <> "**", answer ]

dayOf :: String -> Maybe Day
dayOf text = do
  day <- Days.fromIso text
  if Days.toIso day == text then Just day else Nothing

dated :: Day -> String
dated day = Days.spoken day <> " de " <> show (Days.parts day).year

guide :: String -> String
guide day = "\xfeff" <> joinWith "\r\n"
  [ "SUAS NOTAS DO LAINBIT"
  , "Cópia salva em " <> fromMaybe day (dated <$> dayOf day) <> "."
  , ""
  , "O QUE TEM AQUI"
  , "Páginas: suas páginas, uma em cada arquivo."
  , "Diário: um arquivo para cada dia."
  , "Redações: seus textos, se você escreveu algum."
  , fullCopy <> ": tudo junto, para trazer de volta ao lainbit."
  , ""
  , "PARA LER"
  , "Os arquivos terminados em .md são texto comum. Abra com o Bloco de Notas ou outro editor de texto."
  , "Eles também abrem no Obsidian e no Logseq: escolha esta pasta lá dentro."
  , ""
  , "PARA TRAZER DE VOLTA"
  , "1. Abra o lainbit no navegador."
  , "2. Toque em Personalizar e depois em Notas."
  , "3. Escolha Trazer de uma cópia e aponte para o arquivo .zip que você baixou. O "
      <> fullCopy
      <> " também serve."
  , "Nada do que já estiver lá é apagado."
  , ""
  , "Mudar um arquivo .md aqui não muda o que está no lainbit."
  , "Guarde esta cópia em mais de um lugar, como um pendrive ou seu e-mail."
  , ""
  ]
