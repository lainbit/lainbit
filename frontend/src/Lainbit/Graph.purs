module Lainbit.Graph
  ( Node
  , Placed
  , Edge
  , Picture
  , picture
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_, traverse_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), maybe)
import Data.Nullable (toMaybe)
import Data.String (toLower)
import Data.String.CodeUnits (length)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn1, mkEffectFn1, runEffectFn1)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Browser (Thing, call, get, page, run, set, the, thing)
import Lainbit.Types (PageInfo)

type Node = { name :: String, width :: Number }

type Placed = { name :: String, width :: Number, x :: Number, y :: Number }

type Edge = { source :: Int, target :: Int }

type Picture = { nodes :: Array Placed, edges :: Array Edge, width :: Number, height :: Number }

foreign import forceCollide :: EffectFn1 (Node -> Number) Thing
foreign import forceLink :: EffectFn1 (Array Edge) Thing
foreign import forceManyBody :: Effect Thing
foreign import forceSimulation :: EffectFn1 (Array Thing) Thing
foreign import forceX :: Effect Thing
foreign import forceY :: Effect Thing

picture :: (String -> String) -> Array PageInfo -> Picture
picture title pages = unsafePerformEffect (place nodes edges)
  where
  links = do
    page <- pages
    link <- page.links
    case Array.findIndex (\p -> sameName p.name link) pages, Array.findIndex (\p -> p.name == page.name) pages of
      Just target, Just source | source /= target -> [ { source, target } ]
      _, _ -> []

  linked index = Array.any (\edge -> edge.source == index || edge.target == index) links

  shown = Array.filter (\entry -> not entry.page.journal || linked entry.index)
    (Array.mapWithIndex (\index page -> { index, page }) pages)

  nodes = map (\entry -> { name: entry.page.name, width: toNumber (length (title entry.page.name)) * 9.2 + 40.0 }) shown

  edges = Array.mapMaybe renumber links

  renumber edge = { source: _, target: _ } <$> position edge.source <*> position edge.target
  position index = Array.findIndex (\entry -> entry.index == index) shown

  sameName a b = toLower a == toLower b

place :: Array Node -> Array Edge -> Effect Picture
place nodes edges = do
  main <- get "document" page >>= call "querySelector" [ thing "main" ]
  space <- maybe (get "innerWidth" page) (get "clientWidth") (toMaybe main)
  let
    room = max 290.0 (space - 2.0 * padding)
    moving = map (\{ name, width } -> thing { name, width }) nodes
  links <- runEffectFn1 forceLink (map (\{ source, target } -> { source, target }) edges) >>= call "distance" [ thing 130 ]
  charge <- forceManyBody >>= call "strength" [ thing (-420) ]
  across <- forceX >>= call "strength" [ thing 0.06 ]
  down <- forceY >>= call "strength" [ thing 0.12 ]
  collide <- runEffectFn1 forceCollide \node -> min node.width (room * 0.45) / 2.0 + 14.0
  simulation <- runEffectFn1 forceSimulation moving
  traverse_ (\{ name, force } -> run "force" [ thing name, force ] simulation)
    [ { name: "link", force: links }
    , { name: "charge", force: charge }
    , { name: "x", force: across }
    , { name: "y", force: down }
    , { name: "collide", force: collide }
    ]
  walls <- within room
  run "force" [ thing "within", walls ] simulation
  run "stop" [] simulation
  run "tick" [ thing 300 ] simulation
  pure (framed edges (map the moving))

within :: Number -> Effect Thing
within room = do
  held <- Ref.new []
  let
    force = thing do
      nodes <- Ref.read held
      for_ nodes \node -> do
        width <- get "width" node
        x <- get "x" node
        let reach = max 0.0 ((room - width) / 2.0)
        set "x" (max (-reach) (min reach x)) node
  set "initialize" (mkEffectFn1 \nodes -> Ref.write nodes held) force
  pure force

framed :: Array Edge -> Array Placed -> Picture
framed edges placed =
  { nodes: map (\{ name, width, x, y } -> { name, width, x: x - left, y: y - top }) placed
  , edges
  , width: right - left
  , height: bottom - top
  }
  where
  left = foldl min 0.0 (map (\node -> node.x - node.width / 2.0) placed) - padding
  right = foldl max 0.0 (map (\node -> node.x + node.width / 2.0) placed) + padding
  top = foldl min 0.0 (map (\node -> node.y - nodeHeight / 2.0) placed) - padding
  bottom = foldl max 0.0 (map (\node -> node.y + nodeHeight / 2.0) placed) + padding

padding :: Number
padding = 20.0

nodeHeight :: Number
nodeHeight = 48.0
