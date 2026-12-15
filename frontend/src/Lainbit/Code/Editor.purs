module Lainbit.Code.Editor
  ( Options
  , Handle
  , mount
  , languages
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldM)
import Data.Maybe (Maybe(..))
import Data.Nullable (toMaybe)
import Data.Traversable (sequence, traverse)
import Data.Tuple (Tuple(..), fst, snd)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, mkEffectFn1, mkEffectFn2, runEffectFn1)
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as Object
import Lainbit.Browser (Thing, call, construct, get, run, thing)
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
foreign import editorView :: Thing
foreign import drawSelection :: Effect Thing
foreign import highlightActiveLine :: Effect Thing
foreign import keymap :: Thing
foreign import lineNumbers :: Effect Thing
foreign import placeholder :: EffectFn1 String Thing
foreign import tags :: Thing
foreign import lua :: Thing
foreign import stateEffect :: Thing
foreign import stateField :: Thing
foreign import decoration :: Thing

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
  keys <- call "of" [ thing (own <> closeBracketsKeymap <> defaultKeymap <> historyKeymap <> [ indentWithTab ]) ] keymap
  basics <- sequence
    [ lineNumbers, history, drawSelection, indentOnInput, bracketMatching, closeBrackets, highlightActiveLine, runEffectFn1 syntaxHighlighting colors ]
  label <- get "contentAttributes" editorView >>= call "of" [ thing (Object.singleton "aria-label" (words.code.codeIn options.language)) ]
  listener <- get "updateListener" editorView >>= call "of" [ thing (mkEffectFn1 (tell options.onChange)) ]
  hinted <- if options.hint == "" then pure [] else Array.singleton <$> runEffectFn1 placeholder options.hint
  grammar <- traverse snd (Array.filter (\(Tuple name _) -> name == options.language) grammars)
  state <- call "create" [ thing { doc: options.code, extensions: [ keys ] <> basics <> [ label, listener, problemField ] <> hinted <> grammar } ] editorState
  view <- construct editorView [ thing { parent, state: state :: Thing } ]
  pure { destroy: run "destroy" [] view, focus: focus view, sync: sync view, mark: markProblem view, goTo: goTo view }
  where
  own =
    [ binding "ArrowUp" (leave (\_ line -> line == 1) options.onLeaveUp)
    , binding "ArrowDown" (leave (\lines line -> line == lines) options.onLeaveDown)
    , binding "Escape" \_ -> true <$ options.onEscape
    , binding "Shift-Enter" \_ -> options.onRun
    , binding "Mod-Shift-Enter" \_ -> options.onRunAlone
    , binding "Mod-Enter" \_ -> true <$ options.onLeaveDown
    , binding "Backspace" \view -> do
        size <- docOf view >>= get "length"
        if size == 0 then true <$ options.onRemove else pure false
    ]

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
