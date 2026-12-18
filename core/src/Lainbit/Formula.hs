module Lainbit.Formula
  ( readable
  , blockOf
  ) where

import Control.Monad (guard)
import Data.Char (isAlpha, isSpace)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T

blockOf :: Text -> Maybe Text
blockOf source = do
  inner <- T.stripPrefix "$$" (T.strip source) >>= T.stripSuffix "$$"
  guard (not (T.null inner) && not ("$$" `T.isInfixOf` inner))
  pure inner

readable :: Text -> Text
readable = T.unwords . T.words . T.concatMap apart . linear
  where
    apart letter
      | letter `elem` ("=<>≤≥≠≈≡→←⇒⇔∈∉⊂⊆∪∩×÷±" :: String) = T.pack [' ', letter, ' ']
      | otherwise = T.singleton letter

linear :: Text -> Text
linear source = case T.uncons source of
  Nothing -> ""
  Just ('^', rest) -> scripted "^" raised rest
  Just ('_', rest) -> scripted "_" lowered rest
  Just (letter, _) | letter `elem` ['\\', '{'] -> let (shown, rest) = atom source in shown <> linear rest
  Just ('}', rest) -> linear rest
  Just ('-', rest) -> "−" <> linear rest
  Just (letter, rest) -> T.cons letter (linear rest)

scripted :: Text -> Map Char Char -> Text -> Text
scripted sign letters source = shown <> linear rest
  where
    (inner, rest) = atom source
    shown = case traverse (`Map.lookup` letters) (T.unpack inner) of
      Just small -> T.pack small
      Nothing -> sign <> grouped inner

atom :: Text -> (Text, Text)
atom source = case T.uncons source of
  Just ('{', rest) -> let (inner, after) = group rest in (linear inner, after)
  Just ('\\', rest) -> command rest
  Just ('-', rest) -> ("−", rest)
  Just (letter, rest) -> (T.singleton letter, rest)
  Nothing -> ("", "")

group :: Text -> (Text, Text)
group source = go (0 :: Int) 0
  where
    go depth size = case T.uncons (T.drop size source) of
      Nothing -> (source, "")
      Just ('}', rest) | depth == 0 -> (T.take size source, rest)
      Just ('}', _) -> go (depth - 1) (size + 1)
      Just ('{', _) -> go (depth + 1) (size + 1)
      Just _ -> go depth (size + 1)

command :: Text -> (Text, Text)
command source
  | T.null name = case T.uncons source of
      Just (letter, rest)
        | letter `elem` [',', ';', ':', ' '] -> (" ", rest)
        | letter == '!' -> ("", rest)
        | letter == '\\' -> ("\n", rest)
        | otherwise -> (T.singleton letter, rest)
      Nothing -> ("", "")
  | name `elem` ["frac", "dfrac", "tfrac"] =
      let (over, below) = atom after
          (under, rest) = atom below
       in (grouped over <> "/" <> grouped under, rest)
  | name == "sqrt" = let (inner, rest) = atom after in ("√" <> grouped inner, rest)
  | name `elem` ["left", "right", "displaystyle", "limits"] = ("", after)
  | name `elem` ["text", "mathrm", "mathbf", "mathbb", "operatorname", "vec", "bar", "hat", "overline"] =
      atom after
  | otherwise = (fromMaybe name (Map.lookup name symbols), after)
  where
    (name, following) = T.span isAlpha source
    after = T.dropWhile isSpace following

grouped :: Text -> Text
grouped inner
  | T.length inner <= 1 || T.all (`notElem` (" +−=/*·×" :: String)) inner = inner
  | otherwise = "(" <> inner <> ")"

raised, lowered :: Map Char Char
raised =
  Map.fromList
    (zip "0123456789+−=()niabcdefghjklmoprstuvwxyz " "⁰¹²³⁴⁵⁶⁷⁸⁹⁺⁻⁼⁽⁾ⁿⁱᵃᵇᶜᵈᵉᶠᵍʰʲᵏˡᵐᵒᵖʳˢᵗᵘᵛʷˣʸᶻ ")
lowered = Map.fromList (zip "0123456789+−=()aehijklmnoprstuvx " "₀₁₂₃₄₅₆₇₈₉₊₋₌₍₎ₐₑₕᵢⱼₖₗₘₙₒₚᵣₛₜᵤᵥₓ ")

symbols :: Map Text Text
symbols =
  Map.fromList
    [ ("alpha", "α")
    , ("beta", "β")
    , ("gamma", "γ")
    , ("delta", "δ")
    , ("varepsilon", "ε")
    , ("epsilon", "ϵ")
    , ("theta", "θ")
    , ("lambda", "λ")
    , ("mu", "μ")
    , ("pi", "π")
    , ("rho", "ρ")
    , ("sigma", "σ")
    , ("tau", "τ")
    , ("phi", "φ")
    , ("varphi", "φ")
    , ("omega", "ω")
    , ("Gamma", "Γ")
    , ("Delta", "Δ")
    , ("Theta", "Θ")
    , ("Lambda", "Λ")
    , ("Sigma", "Σ")
    , ("Phi", "Φ")
    , ("Omega", "Ω")
    , ("times", "×")
    , ("cdot", "·")
    , ("div", "÷")
    , ("pm", "±")
    , ("leq", "≤")
    , ("le", "≤")
    , ("geq", "≥")
    , ("ge", "≥")
    , ("neq", "≠")
    , ("ne", "≠")
    , ("approx", "≈")
    , ("equiv", "≡")
    , ("infty", "∞")
    , ("to", "→")
    , ("rightarrow", "→")
    , ("leftarrow", "←")
    , ("Rightarrow", "⇒")
    , ("Leftrightarrow", "⇔")
    , ("iff", "⇔")
    , ("implies", "⇒")
    , ("in", "∈")
    , ("notin", "∉")
    , ("subset", "⊂")
    , ("subseteq", "⊆")
    , ("cup", "∪")
    , ("cap", "∩")
    , ("emptyset", "∅")
    , ("forall", "∀")
    , ("exists", "∃")
    , ("neg", "¬")
    , ("land", "∧")
    , ("lor", "∨")
    , ("sum", "∑")
    , ("prod", "∏")
    , ("int", "∫")
    , ("partial", "∂")
    , ("nabla", "∇")
    , ("circ", "°")
    , ("angle", "∠")
    , ("ldots", "…")
    , ("cdots", "⋯")
    , ("dots", "…")
    , ("quad", "  ")
    ]
