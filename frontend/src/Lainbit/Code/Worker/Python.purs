module Lainbit.Code.Worker.Python (main) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Either (Either(..), hush)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (joinWith)
import Effect (Effect)
import Effect.Aff (Aff, attempt, launchAff_)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Lainbit.Code.Worker (blank, cells, emit, listen, post)

base :: String
base = "https://cdn.jsdelivr.net/pyodide/v314.0.8/full/"

foreign import data Engine :: Type

foreign import data Scope :: Type

foreign import loadImpl :: String -> String -> (String -> String -> Effect Unit) -> Effect (Promise Engine)

foreign import newScope :: Engine -> Effect Scope

foreign import runCell :: Engine -> Scope -> String -> String -> Effect String

foreign import destroy :: Scope -> Effect Unit

type Outcome = { value :: Maybe String, error :: Maybe String, line :: Maybe Int }

engine :: Ref (Maybe Engine)
engine = unsafePerformEffect (Ref.new Nothing)

counter :: Ref Int
counter = unsafePerformEffect (Ref.new 0)

helper :: String
helper = joinWith "\n"
  [ "import ast, json, sys, traceback"
  , "def new_scope():"
  , "    return {'__name__': '__main__'}"
  , "def run_cell(source, scope, name):"
  , "    try:"
  , "        tree = ast.parse(source, name, 'exec')"
  , "        last = None"
  , "        if tree.body and isinstance(tree.body[-1], ast.Expr):"
  , "            last = ast.Expression(tree.body.pop().value)"
  , "        exec(compile(tree, name, 'exec'), scope)"
  , "        if last is not None:"
  , "            value = eval(compile(last, name, 'eval'), scope)"
  , "            if value is not None:"
  , "                return json.dumps({'value': repr(value)})"
  , "        return json.dumps({})"
  , "    except BaseException as error:"
  , "        line = error.lineno if isinstance(error, SyntaxError) and error.filename == name else None"
  , "        for frame in traceback.extract_tb(error.__traceback__):"
  , "            if frame.filename == name:"
  , "                line = frame.lineno"
  , "        lines = ''.join(traceback.format_exception_only(type(error), error)).splitlines()"
  , "        text = '\\n'.join(part for part in lines if not part.lstrip().startswith('File \"<cell')).strip()"
  , "        return json.dumps({'error': text, 'line': line})"
  , "    finally:"
  , "        sys.stdout.flush()"
  , "        sys.stderr.flush()"
  ]

prepare :: Aff Engine
prepare = toAffE (loadImpl base helper \kind text -> emit blank { kind = kind, text = text <> "\n" })

main :: Effect Unit
main = listen \message -> launchAff_ do
  ready <- liftEffect (Ref.read engine)
  loaded <- case ready of
    Just found -> pure (Just found)
    Nothing -> do
      liftEffect (post { "type": "loading" })
      result <- attempt prepare
      case result of
        Right found -> Just found <$ liftEffect (Ref.write (Just found) engine)
        Left _ -> Nothing <$ liftEffect (post { "type": "broken" })
  case loaded of
    Nothing -> pure unit
    Just python -> do
      liftEffect (post { "type": "running" })
      scope <- liftEffect (newScope python)
      liftEffect (Ref.write 0 counter)
      cells message.cells \source -> liftEffect do
        index <- Ref.modify (_ + 1) counter
        text <- runCell python scope source ("<cell" <> show index <> ">")
        for_ (hush (parseJson text >>= decodeJson) :: Maybe Outcome) \result -> do
          for_ result.value \shown -> emit blank { kind = "value", text = shown }
          for_ result.error \problem -> emit blank { kind = "error", text = problem, line = fromMaybe 0 result.line }
      liftEffect do
        destroy scope
        post { "type": "done" }
