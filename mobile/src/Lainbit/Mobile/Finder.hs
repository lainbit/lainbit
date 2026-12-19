module Lainbit.Mobile.Finder
  ( Found (..)
  , choices
  ) where

import Data.List (elemIndex, sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Calendar (titleOf)
import Lainbit.Curriculum (curriculum)
import Lainbit.Lessons (lessonsOf)
import Lainbit.Mobile.Lessons (attend)
import Lainbit.Mobile.Model
import Lainbit.Notes (PageInfo (..), pageInfo, sameName)
import Lainbit.Roadmap (Lesson (..), Topic (..))
import Lainbit.Search (simplify)
import Lainbit.Tree qualified as Tree

data Found = Found {label :: Text, hint :: Text, msg :: Msg}

data Entry = Entry {plain :: Text, choice :: Found}

entry :: Text -> Text -> Msg -> Entry
entry label hint msg = Entry {plain = simplify label, choice = Found {label, hint, msg}}

choices :: Model -> [Found]
choices model = map (.choice) (take most found) <> [Found wanted "criar página" (CreateNamed wanted) | isNew]
  where
    most = 9
    wanted = T.strip model.query
    found = filter (T.isInfixOf (simplify wanted) . (.plain)) entries
    entries = map pageEntry (sortOn rank infos) <> topics <> corners <> detailed
    detailed = if T.length wanted < 3 then [] else lectures <> goals
    infos = map pageInfo model.pages
    isNew = not (T.null wanted) && not (any (sameName wanted . (.name)) infos)
    recent = case model.screens of
      Note name : _ -> filter (/= name) model.recent
      _ -> model.recent
    rank info = (fromMaybe maxBound (elemIndex info.name recent), info.journal)
    pageEntry info =
      entry
        (titleOf info.name)
        ( if info.journal
            then "diário"
            else T.intercalate " / " (map (.name) (Tree.ancestors infos info.name))
        )
        (Open info.name)

topics, corners, lectures, goals :: [Entry]
topics = [entry topic.title "assunto" (Go (Discipline topic.slug)) | topic <- curriculum]
corners =
  [ entry "Todas as páginas" "lista" (Tab Library)
  , entry "Curso de computação" "computação" (Tab Course)
  , entry "Áreas da computação" "computação" (Go (Areas Nothing))
  , entry "Projetos" "computação" (Go Projects)
  ]
lectures =
  [ entry lesson.title ("aula de " <> topic.title) (attend topic lesson)
  | topic <- curriculum
  , lesson <- lessonsOf topic.slug
  ]
goals = [entry goal topic.title (Go (Discipline topic.slug)) | topic <- curriculum, goal <- topic.goals]
