module Lainbit.Tips
  ( tipFor
  , samples
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Facts

tipFor :: Fact -> Text
tipFor fact = case fact.operation of
  Multiply -> times left right
  Add -> plus left right
  Subtract -> minus left right
  Divide ->
    say
      [ "Pense na tabuada do " <> n right
      , n right <> " vezes quanto dá " <> n left <> "? " <> n right <> " × " <> n result <> " = " <> n left
      ]
  Squares -> square left
  Roots ->
    say
      [ "Procure o número que vezes ele mesmo dá " <> n left
      , n result <> " × " <> n result <> " = " <> n left
      ]
  Powers
    | fact.row == 3 ->
        say
          [ "Cubo é o número três vezes"
          , n left <> " × " <> n left <> " = " <> n (left * left) <> ", vezes " <> n left <> " dá " <> n result
          ]
    | otherwise ->
        say
          [ "Cada passo multiplica por " <> n left
          , T.intercalate ", " [n (left ^ power) | power <- [1 .. right]]
          ]
  Complements -> complement left right
  Doubles
    | ones == 0 ->
        say
          [ "Dobre só as dezenas e ponha o zero"
          , n (tens `div` 10)
              <> " + "
              <> n (tens `div` 10)
              <> " = "
              <> n (tens `div` 5)
              <> ", então "
              <> n result
          ]
    | otherwise ->
        say
          [ "Dobre as dezenas e as unidades separado"
          , T.intercalate ", " [sumOf tens tens, sumOf ones ones, "junta e dá " <> n result]
          ]
  Halves
    | ones == 0 && even (left `div` 10) ->
        say
          [ "Ache a metade sem o zero e ponha ele de volta"
          , halfOf (left `div` 10) <> ", então " <> n result
          ]
    | even (tens `div` 10) ->
        say
          [ "Divida as dezenas e as unidades separado"
          , halfOf tens <> ", metade de " <> n ones <> " é " <> n (ones `div` 2) <> ", junta e dá " <> n result
          ]
    | otherwise ->
        say
          [ "Quebre em " <> n (tens - 10) <> " e " <> n (10 + ones) <> ", que são fáceis de dividir"
          , sumOf ((tens - 10) `div` 2) ((10 + ones) `div` 2)
          ]
  Percents -> percent left right
  where
    (left, right) = numbersOf fact
    result = answerOf fact
    tens = left `div` 10 * 10
    ones = left `mod` 10

say :: [Text] -> Text
say = T.unwords . map (<> ".")

n :: Int -> Text
n = T.pack . show

sumOf :: Int -> Int -> Text
sumOf a b = n a <> " + " <> n b <> " = " <> n (a + b)

halfOf :: Int -> Text
halfOf whole = "Metade de " <> n whole <> " é " <> n (whole `div` 2)

times :: Int -> Int -> Text
times a b
  | (min a b, max a b) == (7, 8) = say ["Lembre da sequência 5, 6, 7, 8", "Ou seja, 56 = 7 × 8"]
  | a == b && a > 2 =
      say
        [ n a <> " × " <> n a <> " é um quadrado, vale decorar junto com os outros"
        , n a <> "² = " <> n (a * a)
        ]
  | rank a <= rank b = timesBy a b
  | otherwise = timesBy b a

rank :: Int -> Int
rank factor = length (takeWhile (/= factor) [10, 1, 2, 5, 9, 4, 8, 3, 6, 7])

timesBy :: Int -> Int -> Text
timesBy factor other = case factor of
  10 -> say ["Vezes 10 é só pôr um zero no fim", n other <> " vira " <> n result]
  1 -> say ["Vezes 1 não muda nada, continua " <> n other]
  2 -> say ["Vezes 2 é o dobro", sumOf other other]
  5 -> say ["Vezes 5 é a metade de vezes 10", halfOf (other * 10)]
  9 ->
    say ["Vezes 9 é vezes 10 menos uma vez", n (other * 10) <> " − " <> n other <> " = " <> n result]
  4 -> say ["Vezes 4 é dobrar duas vezes", listing [other, 2 * other, result]]
  8 -> say ["Vezes 8 é dobrar três vezes", listing [other, 2 * other, 4 * other, result]]
  3 -> say ["Vezes 3 é o dobro mais uma vez", sumOf (2 * other) other]
  6 -> say ["Vezes 6 é vezes 5 mais uma vez", sumOf (5 * other) other]
  _ -> say ["Vezes 7 é vezes 5 mais o dobro", sumOf (5 * other) (2 * other)]
  where
    result = factor * other
    listing = T.intercalate ", " . map n

plus :: Int -> Int -> Text
plus a b
  | a == b = say ["Dobro de " <> n a <> " é " <> n result]
  | big == 9 || small == 9 =
      let other = if a == 9 then b else a
       in say ["Somar 9 é somar 10 e tirar 1", sumOf other 10 <> ", menos 1 dá " <> n result]
  | big - small == 1 = say ["Use o dobro", sumOf small small <> ", mais 1 dá " <> n result]
  | result > 10 && big < 10 =
      say
        [ "Complete o 10 primeiro"
        , sumOf big gap <> ", sobram " <> n (small - gap) <> ", dá " <> n result
        ]
  | otherwise =
      say
        [ "Comece pelo maior e conte " <> n small <> " para frente"
        , n big <> ", depois " <> n result
        ]
  where
    (small, big) = (min a b, max a b)
    result = a + b
    gap = 10 - big

minus :: Int -> Int -> Text
minus a b
  | b == 9 && a > 10 =
      say
        ["Tirar 9 é tirar 10 e devolver 1", n a <> " − 10 = " <> n (a - 10) <> ", mais 1 dá " <> n (a - b)]
  | otherwise =
      say ["Pense ao contrário", "Quanto falta de " <> n b <> " até " <> n a <> "? " <> sumOf b (a - b)]

square :: Int -> Text
square base
  | base <= 10 = say [n base <> "² é " <> n base <> " × " <> n base <> ", que dá " <> n (base * base)]
  | base == 20 = "20² é 2 × 2 com dois zeros, 400."
  | otherwise =
      say
        [ "De 11 a 19, some o número com a unidade, ponha um zero e some o quadrado da unidade"
        , sumOf base unit
            <> (", vira " <> n ((base + unit) * 10))
            <> (", mais " <> n (unit * unit) <> " dá " <> n (base * base))
        ]
  where
    unit = base `mod` 10

complement :: Int -> Int -> Text
complement part whole
  | whole == 10 = "Os pares que dão 10 são 1 e 9, 2 e 8, 3 e 7, 4 e 6, 5 e 5."
  | part `mod` step == 0 =
      say
        [ "Conte de " <> n step <> " em " <> n step
        , "De " <> n part <> " até " <> n whole <> " faltam " <> n result
        ]
  | next == whole = say ["Falta pouco para " <> n whole, sumOf part result]
  | otherwise =
      say
        [ "Vá até a próxima " <> (if step == 10 then "dezena" else "centena") <> " e depois até " <> n whole
        , sumOf part (next - part) <> ", e " <> sumOf next (whole - next)
        , "Total " <> n result
        ]
  where
    step = whole `div` 10
    result = whole - part
    next = (part `div` step + 1) * step

percent :: Int -> Int -> Text
percent share base = case share of
  10 -> say ["10% é dividir por 10", "Tire um zero de " <> n base <> " e fica " <> n result]
  50 -> say ["50% é a metade", halfOf base]
  25 -> say ["25% é a metade da metade", T.intercalate ", " (map n [base, base `div` 2, result])]
  20 -> say ["20% é dividir por 5", n base <> " ÷ 5 = " <> n result]
  _ ->
    say
      [ "5% é a metade de 10%"
      , "10% de " <> n base <> " é " <> n (base `div` 10) <> ", metade dá " <> n result
      ]
  where
    result = share * base `div` 100

samples :: Operation -> [Fact]
samples operation = [Fact {operation, row, step} | (row, step) <- places]
  where
    places = case operation of
      Multiply -> [(9, 7), (5, 8), (8, 6), (7, 8)]
      Add -> [(9, 6), (8, 5), (7, 6)]
      Subtract -> [(9, 6), (8, 5)]
      Divide -> [(8, 7), (6, 9)]
      Squares -> [(2, 3), (2, 10)]
      Roots -> [(2, 2)]
      Powers -> [(2, 8), (3, 4)]
      Complements -> [(10, 3), (100, 6), (1000, 2)]
      Doubles -> [(3, 7)]
      Halves -> [(3, 7), (4, 3)]
      Percents -> [(10, 4), (25, 5), (20, 4), (5, 6)]
