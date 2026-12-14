module Lainbit.Copy.FileName (Wanted, place) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String (Pattern(..), joinWith, length, split, toLower, toUpper, trim)
import Data.String.CodePoints as Points
import Data.String.Regex (Regex, test)
import Data.String.Regex as Regex
import Data.String.Regex.Flags as Flags
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Traversable (mapAccumL)
import Data.Tuple (Tuple(..))
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Browser (call, thing)

type Wanted = { root :: String, folders :: Array String, name :: String }

place :: Array Wanted -> Array String
place wanted = (mapAccumL next Set.empty wanted).value
  where
  next :: Set String -> Wanted -> { accum :: Set String, value :: String }
  next taken file = { accum: Set.insert (folded path) taken, value: path <> ".md" }
    where
    path = free taken (pathOf file) 1

free :: Set String -> String -> Int -> String
free taken path number = if Set.member (folded option) taken then free taken path (number + 1) else option
  where
  option = if number == 1 then path else path <> " (" <> show number <> ")"

folded :: String -> String
folded = toLower <<< toUpper

pathOf :: Wanted -> String
pathOf { root, folders, name } = if length deep <= longest then deep else joinWith "/" [ root, leaf ]
  where
  segments = split (Pattern "/") name
  leaf = safe (fromMaybe name (Array.last segments))
  above = map (folder <<< safe) (folders <> fromMaybe [] (Array.init segments))
  deep = joinWith "/" ([ root ] <> above <> [ leaf ])

folder :: String -> String
folder name = if test looksLikeFile name then name <> "_" else name

safe :: String -> String
safe = composed >>> swapped >>> trim >>> shortened >>> bare >>> guarded
  where
  guarded name
    | name == "" = "Sem nome"
    | test reserved name || test hidden name = "_" <> name
    | otherwise = name

composed :: String -> String
composed text = unsafePerformEffect (call "normalize" [ thing "NFC" ] (thing text))

swapped :: String -> String
swapped text = foldl (\now (Tuple from to) -> Regex.replace from to now) text
  [ Tuple (everywhere "[\\u0000-\\u001f\\u007f-\\u009f\\u2028\\u2029]+") " "
  , Tuple (everywhere "[\\u200e\\u200f\\u202a-\\u202e\\u2066-\\u2069\\ufeff]|\\p{Cs}") ""
  , Tuple (everywhere "[?*]") ""
  , Tuple (everywhere "\"") "'"
  , Tuple (everywhere "<") "("
  , Tuple (everywhere ">") ")"
  , Tuple (everywhere "[:\\\\|/]") "-"
  , Tuple (everywhere "\\s+") " "
  ]

everywhere :: String -> Regex
everywhere pattern = unsafeRegex pattern (Flags.global <> Flags.unicode)

bare :: String -> String
bare = Regex.replace (everywhere "[\\s.\\u200d]+$") ""

shortened :: String -> String
shortened name =
  if letters > mostLetters then shortened (Points.take mostLetters name)
  else if weight name > mostBytes then shortened (Points.take (letters - 1) name)
  else name
  where
  letters = Points.length name

weight :: String -> Int
weight = fourBytes >>> threeBytes >>> length
  where
  fourBytes = Regex.replace (everywhere "[\\u{10000}-\\u{10ffff}]") "xxxx"
  threeBytes = Regex.replace (everywhere "[^\\u0000-\\u007f]") "xxx"

reserved :: Regex
reserved = unsafeRegex ("^(" <> joinWith "|" names <> ")\\s*(\\.|$)") Flags.ignoreCase
  where
  names =
    [ "con", "prn", "aux", "nul", "conin\\$", "conout\\$", "clock\\$", "(com|lpt)[0-9\\u00b9\\u00b2\\u00b3]" ]

hidden :: Regex
hidden = unsafeRegex "^\\." Flags.noFlags

looksLikeFile :: Regex
looksLikeFile = unsafeRegex "\\.md$" Flags.ignoreCase

mostLetters :: Int
mostLetters = 70

mostBytes :: Int
mostBytes = 130

longest :: Int
longest = 170
