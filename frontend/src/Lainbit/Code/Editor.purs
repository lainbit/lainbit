module Lainbit.Code.Editor
  ( Options
  , Handle
  , mount
  , languages
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldM)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.Nullable (toMaybe)
import Data.String.CodeUnits (indexOf', length) as Text
import Data.String.Pattern (Pattern(..))
import Data.Traversable (sequence, traverse)
import Data.Tuple (Tuple(..), fst, snd)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, mkEffectFn1, mkEffectFn2, runEffectFn1)
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as Object
import Lainbit.Browser (Thing, call, construct, get, run, set, thing)
import Lainbit.Words.Editor (words)
import Web.DOM (Node)

type Options =
  { language :: String
  , code :: String
  , onChange :: String -> Effect Unit
  , onLeaveUp :: Effect Unit
  , onLeaveDown :: Effect Unit
  , onRemove :: Effect Unit
  , onEscape :: Effect Unit
  , onRun :: Effect Boolean
  , onRunAlone :: Effect Boolean
  , hint :: String
  }

type Handle =
  { destroy :: Effect Unit
  , focus :: Boolean -> Effect Unit
  , sync :: String -> Effect Unit
  , mark :: Int -> Effect Unit
  , goTo :: Int -> Effect Unit
  }

foreign import closeBrackets :: Effect Thing
foreign import closeBracketsKeymap :: Array Thing
foreign import defaultKeymap :: Array Thing
foreign import history :: Effect Thing
foreign import historyKeymap :: Array Thing
foreign import indentWithTab :: Thing
foreign import selectLine :: Thing
foreign import cpp :: Effect Thing
foreign import javascript :: EffectFn1 { typescript :: Boolean } Thing
foreign import python :: Effect Thing
foreign import rust :: Effect Thing
foreign import sql :: Effect Thing
foreign import highlightStyle :: Thing
foreign import streamLanguage :: Thing
foreign import bracketMatching :: Effect Thing
foreign import indentOnInput :: Effect Thing
foreign import syntaxHighlighting :: EffectFn1 Thing Thing
foreign import haskell :: Thing
foreign import shell :: Thing
foreign import annotation :: Thing
foreign import editorState :: Thing
foreign import editorSelection :: Thing
foreign import editorView :: Thing
foreign import drawSelection :: Effect Thing
foreign import dropCursor :: Effect Thing
foreign import highlightActiveLine :: Effect Thing
foreign import highlightActiveLineGutter :: Effect Thing
foreign import highlightSpecialChars :: Effect Thing
foreign import rectangularSelection :: EffectFn1 Thing Thing
foreign import viewPlugin :: Thing
foreign import keymap :: Thing
foreign import lineNumbers :: Effect Thing
foreign import placeholder :: EffectFn1 String Thing
foreign import tags :: Thing
foreign import lua :: Thing
foreign import stateEffect :: Thing
foreign import stateField :: Thing
foreign import decoration :: Thing
foreign import search :: EffectFn1 { top :: Boolean } Thing
foreign import searchKeymap :: Array Thing
foreign import openSearchPanel :: EffectFn1 Thing Boolean
foreign import closeSearchPanel :: EffectFn1 Thing Boolean
foreign import searchPanelOpen :: EffectFn1 Thing Boolean

grammars :: Array (Tuple String (Effect Thing))
grammars =
  [ Tuple "haskell" (call "define" [ haskell ] streamLanguage)
  , Tuple "bash" (call "define" [ shell ] streamLanguage)
  , Tuple "c" cpp
  , Tuple "cpp" cpp
  , Tuple "javascript" (runEffectFn1 javascript { typescript: false })
  , Tuple "typescript" (runEffectFn1 javascript { typescript: true })
  , Tuple "python" python
  , Tuple "lua" (call "define" [ lua ] streamLanguage)
  , Tuple "rust" rust
  , Tuple "sql" sql
  ]

languages :: Array String
languages = Array.cons "texto" (map fst grammars)

colors :: Thing
colors = unsafePerformEffect do
  comment <- tagNamed "comment"
  variable <- tagNamed "variableName"
  functions <- traverse (\kind -> call kind [ variable ] tags) [ "function", "definition" ]
  plain <- traverse painted
    [ { names: [ "keyword", "operatorKeyword", "modifier" ], color: "var(--code-keyword)" }
    , { names: [ "typeName", "className", "namespace" ], color: "var(--code-type)" }
    , { names: [ "string", "character", "regexp" ], color: "var(--code-string)" }
    , { names: [ "number", "bool", "atom" ], color: "var(--code-number)" }
    ]
  let
    others =
      [ thing { tag: functions, color: "var(--code-function)" }
      , thing { tag: comment, color: "var(--muted)", fontStyle: "italic" }
      ]
  call "define" [ thing (plain <> others) ] highlightStyle
  where
  tagNamed name = get name tags :: Effect Thing
  painted { names, color } = (\tag -> thing { tag, color }) <$> traverse tagNamed names

problem :: Thing
problem = unsafePerformEffect (call "define" [] stateEffect)

problemField :: Thing
problemField = unsafePerformEffect do
  none :: Thing <- get "none" decoration
  decorations <- get "decorations" editorView
  call "define"
    [ thing
        { create: \(_ :: Thing) -> none
        , update: mkEffectFn2 \marks transaction -> do
            changed <- get "docChanged" transaction
            effects :: Array Thing <- get "effects" transaction
            foldM pick (if changed then none else marks) effects
        , provide: mkEffectFn1 \field -> call "from" [ field ] decorations :: Effect Thing
        }
    ]
    stateField
  where
  pick current effect = do
    isProblem <- call "is" [ problem ] effect
    if isProblem then get "value" effect else pure current

markProblem :: Thing -> Int -> Effect Unit
markProblem view line = do
  doc <- docOf view
  lines <- get "lines" doc
  marks <-
    if line > 0 && line <= lines then do
      from :: Thing <- call "line" [ thing line ] doc >>= get "from"
      range <- call "line" [ thing { "class": "cm-problem-line" } ] decoration >>= call "range" [ from ]
      call "set" [ thing [ range :: Thing ] ] decoration
    else get "none" decoration
  effect <- call "of" [ marks :: Thing ] problem
  run "dispatch" [ thing { effects: effect :: Thing } ] view

fromOutside :: Thing
fromOutside = unsafePerformEffect (call "define" [] annotation)

binding :: String -> (Thing -> Effect Boolean) -> Thing
binding key command = thing { key, run: mkEffectFn1 command }

mount :: Node -> Options -> Effect Handle
mount parent options = do
  keys <- call "of" [ thing (own <> searchKeymap <> closeBracketsKeymap <> defaultKeymap <> historyKeymap <> [ indentWithTab ]) ] keymap
  basics <- sequence
    [ lineNumbers, highlightActiveLineGutter, highlightSpecialChars, history, drawSelection, dropCursor, indentOnInput, bracketMatching, closeBrackets, highlightActiveLine, runEffectFn1 syntaxHighlighting colors ]
  finder <- runEffectFn1 search { top: true }
  translated <- get "phrases" editorState >>= call "of" [ thing phrases ]
  many <- get "allowMultipleSelections" editorState >>= call "of" [ thing true ]
  altClick <- get "clickAddsSelectionRange" editorView >>= call "of" [ thing (\event -> unsafeAltKey event) ]
  columns <- runEffectFn1 rectangularSelection (thing { eventFilter: \event -> unsafeAltKey event && unsafeShiftKey event })
  label <- get "contentAttributes" editorView >>= call "of" [ thing (Object.singleton "aria-label" (words.code.codeIn options.language)) ]
  listener <- get "updateListener" editorView >>= call "of" [ thing (mkEffectFn1 (tell options.onChange)) ]
  hinted <- if options.hint == "" then pure [] else Array.singleton <$> runEffectFn1 placeholder options.hint
  grammar <- traverse snd (Array.filter (\(Tuple name _) -> name == options.language) grammars)
  state <- call "create" [ thing { doc: options.code, extensions: [ keys ] <> basics <> [ finder, translated, many, altClick, columns, matches, label, listener, problemField ] <> hinted <> grammar } ] editorState
  view <- construct editorView [ thing { parent, state: state :: Thing } ]
  pure { destroy: run "destroy" [] view, focus: focus view, sync: sync view, mark: markProblem view, goTo: goTo view }
  where
  own =
    [ binding "ArrowUp" (leave (\_ line -> line == 1) options.onLeaveUp)
    , binding "ArrowDown" (leave (\lines line -> line == lines) options.onLeaveDown)
    , binding "Escape" \view -> do
        state <- get "state" view
        isSearching <- runEffectFn1 searchPanelOpen state
        ranges :: Array Thing <- get "selection" state >>= get "ranges"
        if isSearching then runEffectFn1 closeSearchPanel view
        else if Array.length ranges > 1 then pure false
        else true <$ options.onEscape
    , binding "Mod-d" nextOccurrence
    , binding "Mod-Shift-l" allOccurrences
    , binding "Mod-h" openReplace
    , thing { key: "Mod-l", run: selectLine }
    , binding "Shift-Enter" \_ -> options.onRun
    , binding "Mod-Shift-Enter" \_ -> options.onRunAlone
    , binding "Mod-Enter" \_ -> true <$ options.onLeaveDown
    , binding "Backspace" \view -> do
        size <- docOf view >>= get "length"
        if size == 0 then true <$ options.onRemove else pure false
    ]

phrases :: Object.Object String
phrases = Object.fromFoldable
  [ Tuple "Find" words.find.find
  , Tuple "Replace" words.find.replace
  , Tuple "next" words.find.next
  , Tuple "previous" words.find.previous
  , Tuple "all" words.find.all
  , Tuple "match case" words.find.matchCase
  , Tuple "regexp" words.find.regexp
  , Tuple "by word" words.find.byWord
  , Tuple "replace" words.find.replaceOne
  , Tuple "replace all" words.find.replaceAll
  , Tuple "close" words.find.close
  , Tuple "Go to line" words.find.goToLine
  , Tuple "go" words.find.go
  , Tuple "current match" words.find.currentMatch
  , Tuple "on line" words.find.onLine
  , Tuple "replaced match on line $" words.find.replacedOnLine
  , Tuple "replaced $ matches" words.find.replacedMany
  ]

openReplace :: Thing -> Effect Boolean
openReplace view = do
  _ <- runEffectFn1 openSearchPanel view
  field <- get "dom" view >>= call "querySelector" [ thing ".cm-search [name=replace]" ]
  case toMaybe field of
    Just input -> do
      run "focus" [] input
      run "select" [] (input :: Thing)
    Nothing -> pure unit
  pure true

unsafeAltKey :: Thing -> Boolean
unsafeAltKey event = unsafePerformEffect (get "altKey" event)

unsafeShiftKey :: Thing -> Boolean
unsafeShiftKey event = unsafePerformEffect (get "shiftKey" event)

type Span = { from :: Int, to :: Int }

spanOf :: Thing -> Effect Span
spanOf range = { from: _, to: _ } <$> get "from" range <*> get "to" range

occurrences :: String -> String -> Array Int
occurrences needle text
  | needle == "" = []
  | otherwise = go 0 []
      where
      go start found = case Text.indexOf' (Pattern needle) start text of
        Just at -> go (at + Text.length needle) (Array.snoc found at)
        Nothing -> found

wordOrSelection :: Thing -> Effect (Maybe Span)
wordOrSelection view = do
  state <- get "state" view
  main <- get "selection" state >>= get "main"
  isEmpty <- get "empty" main
  if isEmpty then do
    head :: Int <- get "head" main
    word <- toMaybe <$> call "wordAt" [ thing head ] state
    traverse spanOf word
  else Just <$> spanOf main

nextOccurrence :: Thing -> Effect Boolean
nextOccurrence view = do
  state <- get "state" view
  selection <- get "selection" state
  main <- get "selection" state >>= get "main"
  isEmpty <- get "empty" main
  if isEmpty then do
    picked <- wordOrSelection view
    case picked of
      Just { from, to } -> do
        run "dispatch" [ thing { selection: { anchor: from, head: to } } ] view
        pure true
      Nothing -> pure false
  else do
    { from, to } <- spanOf main
    text <- textOf view
    needle <- docOf view >>= call "sliceString" [ thing from, thing to ]
    ranges <- get "ranges" selection >>= traverse spanOf
    let
      taken at = Array.any (\r -> r.from == at) ranges
      found = occurrences needle text
      after = Array.filter (\at -> at >= to && not (taken at)) found
      before = Array.filter (\at -> at < to && not (taken at)) found
    case Array.head (after <> before) of
      Just at -> do
        range <- call "range" [ thing at, thing (at + Text.length needle) ] editorSelection
        grown <- call "addRange" [ range :: Thing ] selection
        scroll <- call "scrollIntoView" [ thing at ] editorView
        run "dispatch" [ thing { selection: grown :: Thing, effects: scroll :: Thing } ] view
        pure true
      Nothing -> pure true

allOccurrences :: Thing -> Effect Boolean
allOccurrences view = do
  picked <- wordOrSelection view
  case picked of
    Nothing -> pure false
    Just { from, to } -> do
      text <- textOf view
      needle <- docOf view >>= call "sliceString" [ thing from, thing to ]
      ranges <- traverse (\at -> call "range" [ thing at, thing (at + Text.length needle) ] editorSelection) (occurrences needle text)
      let main = fromMaybe 0 (Array.findIndex (_ == from) (occurrences needle text))
      chosen <- call "create" [ thing (ranges :: Array Thing), thing main ] editorSelection
      run "dispatch" [ thing { selection: chosen :: Thing } ] view
      pure true

matchesIn :: Thing -> Effect Thing
matchesIn view = do
  none :: Thing <- get "none" decoration
  main <- get "state" view >>= get "selection" >>= get "main"
  { from, to } <- spanOf main
  text <- textOf view
  needle <- docOf view >>= call "sliceString" [ thing from, thing to ]
  let
    worth = to > from && to - from <= 200 && not (String.contains (Pattern "\n") needle) && String.trim needle /= ""
    spots = Array.filter (_ /= from) (if worth then occurrences needle text else [])
  if Array.null spots then pure none
  else do
    mark <- call "mark" [ thing { "class": "cm-selectionMatch" } ] decoration
    ranges <- traverse (\at -> call "range" [ thing at, thing (at + Text.length needle) ] mark) spots
    call "set" [ thing (ranges :: Array Thing) ] decoration

matches :: Thing
matches = unsafePerformEffect do
  call "define"
    [ thing $ mkEffectFn1 \view -> do
        first <- matchesIn view
        let box = thing { decorations: first }
        set "update" (mkEffectFn1 \update -> do
            changed <- (||) <$> get "docChanged" update <*> get "selectionSet" update
            when changed do
              current <- get "view" update
              matchesIn current >>= \marks -> set "decorations" marks box
          ) box
        pure box
    , thing { decorations: \plugin -> unsafePerformEffect (get "decorations" plugin) :: Thing }
    ]
    viewPlugin

docOf :: Thing -> Effect Thing
docOf holder = get "state" holder >>= get "doc"

textOf :: Thing -> Effect String
textOf holder = docOf holder >>= call "toString" []

leave :: (Int -> Int -> Boolean) -> Effect Unit -> Thing -> Effect Boolean
leave isAtEdge effect view = do
  main <- get "state" view >>= get "selection" >>= get "main"
  isEmpty <- get "empty" main
  head :: Thing <- get "head" main
  doc <- docOf view
  line <- call "lineAt" [ head ] doc >>= get "number"
  lines <- get "lines" doc
  if isEmpty && isAtEdge lines line then true <$ effect else pure false

tell :: (String -> Effect Unit) -> Thing -> Effect Unit
tell onChange update = do
  isChanged <- get "docChanged" update
  transactions <- get "transactions" update
  notes <- traverse (map toMaybe <<< call "annotation" [ fromOutside ]) (transactions :: Array Thing)
  when (isChanged && not (Array.elem (Just true) notes)) (textOf update >>= onChange)

focus :: Thing -> Boolean -> Effect Unit
focus view atEnd = do
  isFocused <- get "hasFocus" view
  unless isFocused do
    size <- docOf view >>= get "length"
    run "dispatch" [ thing { selection: { anchor: if atEnd then size else 0 } } ] view
    run "focus" [] view

goTo :: Thing -> Int -> Effect Unit
goTo view line = do
  doc <- docOf view
  lines <- get "lines" doc
  when (line > 0 && line <= lines) do
    target <- call "line" [ thing line ] doc
    from :: Int <- get "from" target
    to :: Int <- get "to" target
    scroll <- call "scrollIntoView" [ thing from, thing { y: "center" } ] editorView
    run "dispatch" [ thing { selection: { anchor: to }, effects: scroll :: Thing } ] view
    run "focus" [] view

sync :: Thing -> String -> Effect Unit
sync view code = do
  current <- textOf view
  unless (current == code) do
    size :: Int <- docOf view >>= get "length"
    mark :: Thing <- call "of" [ thing true ] fromOutside
    run "dispatch" [ thing { changes: { from: 0, to: size, insert: code }, annotations: mark } ] view
