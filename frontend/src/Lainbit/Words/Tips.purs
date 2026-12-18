module Lainbit.Words.Tips (tip, samples) where

import Prelude

import Data.Array as Array
import Data.String (joinWith)
import Lainbit.Facts (Drill(..), Fact)
import Lainbit.Facts as Facts
import Lainbit.Language (pick)

say :: String -> String -> String
say pt en = pick { pt, en }

n :: Int -> String
n = show

tip :: Fact -> String
tip fact = case fact.drill of
  Multiply -> times left right
  Add -> plus left right
  Subtract -> minus left right
  Divide -> say
    ("Pense na tabuada do " <> n right <> ". " <> n right <> " vezes quanto dá " <> n left <> "? " <> n right <> " × " <> n result <> " = " <> n left <> ".")
    ("Think of the " <> n right <> " times table. " <> n right <> " times what makes " <> n left <> "? " <> n right <> " × " <> n result <> " = " <> n left <> ".")
  Squares -> square left
  Roots -> say
    ("Procure o número que vezes ele mesmo dá " <> n left <> ". " <> n result <> " × " <> n result <> " = " <> n left <> ".")
    ("Find the number that times itself makes " <> n left <> ". " <> n result <> " × " <> n result <> " = " <> n left <> ".")
  Powers
    | right == 3 && fact.row == 3 -> say
        ("Cubo é o número três vezes. " <> n left <> " × " <> n left <> " = " <> n (left * left) <> ", vezes " <> n left <> " dá " <> n result <> ".")
        ("A cube is the number three times. " <> n left <> " × " <> n left <> " = " <> n (left * left) <> ", times " <> n left <> " makes " <> n result <> ".")
    | otherwise -> say
        ("Cada passo multiplica por " <> n left <> ". " <> ladder <> ".")
        ("Each step multiplies by " <> n left <> ". " <> ladder <> ".")
  Complements -> complement left right
  Doubles
    | ones == 0 -> say
        ("Dobre só as dezenas e ponha o zero. " <> n (tens / 10) <> " + " <> n (tens / 10) <> " = " <> n (tens / 5) <> ", então " <> n result <> ".")
        ("Double the tens and add the zero. " <> n (tens / 10) <> " + " <> n (tens / 10) <> " = " <> n (tens / 5) <> ", so " <> n result <> ".")
    | otherwise -> say
        ("Dobre as dezenas e as unidades separado. " <> n tens <> " + " <> n tens <> " = " <> n (2 * tens) <> ", " <> n ones <> " + " <> n ones <> " = " <> n (2 * ones) <> ", junta e dá " <> n result <> ".")
        ("Double the tens and the ones apart. " <> n tens <> " + " <> n tens <> " = " <> n (2 * tens) <> ", " <> n ones <> " + " <> n ones <> " = " <> n (2 * ones) <> ", together " <> n result <> ".")
  Halves
    | ones == 0 && (left / 10) `mod` 2 == 0 -> say
        ("Ache a metade sem o zero e ponha ele de volta. Metade de " <> n (left / 10) <> " é " <> n (left / 20) <> ", então " <> n result <> ".")
        ("Halve it without the zero, then put it back. Half of " <> n (left / 10) <> " is " <> n (left / 20) <> ", so " <> n result <> ".")
    | (tens / 10) `mod` 2 == 0 -> say
        ("Divida as dezenas e as unidades separado. Metade de " <> n tens <> " é " <> n (tens / 2) <> ", metade de " <> n ones <> " é " <> n (ones / 2) <> ", junta e dá " <> n result <> ".")
        ("Halve the tens and the ones apart. Half of " <> n tens <> " is " <> n (tens / 2) <> ", half of " <> n ones <> " is " <> n (ones / 2) <> ", together " <> n result <> ".")
    | otherwise -> say
        ("Quebre em " <> n (tens - 10) <> " e " <> n (10 + ones) <> ", que são fáceis de dividir. " <> n ((tens - 10) / 2) <> " + " <> n ((10 + ones) / 2) <> " = " <> n result <> ".")
        ("Split it into " <> n (tens - 10) <> " and " <> n (10 + ones) <> ", easy to halve. " <> n ((tens - 10) / 2) <> " + " <> n ((10 + ones) / 2) <> " = " <> n result <> ".")
  Percents -> percent left right
  where
  { left, right } = Facts.numbers fact
  result = Facts.answer fact
  tens = left / 10 * 10
  ones = left `mod` 10
  ladder = joinWith ", " (map (\power -> n (powerOf left power)) (Array.range 1 right))

  times a b
    | (a == 7 && b == 8) || (a == 8 && b == 7) = say
        "Lembre da sequência 5, 6, 7, 8. Ou seja, 56 = 7 × 8."
        "Remember the run 5, 6, 7, 8. That is, 56 = 7 × 8."
    | a == b && a > 2 = say
        (n a <> " × " <> n a <> " é um quadrado, vale decorar junto com os outros. " <> n a <> "² = " <> n result <> ".")
        (n a <> " × " <> n a <> " is a square, worth learning with the others. " <> n a <> "² = " <> n result <> ".")
    | otherwise = timesBy (easier a b) (if easier a b == a then b else a)

  easier a b = if rank a <= rank b then a else b

  rank factor = case factor of
    10 -> 0
    1 -> 1
    2 -> 2
    5 -> 3
    9 -> 4
    4 -> 5
    8 -> 6
    3 -> 7
    6 -> 8
    _ -> 9

  timesBy factor other = case factor of
    10 -> say
      ("Vezes 10 é só pôr um zero no fim. " <> n other <> " vira " <> n result <> ".")
      ("Times 10 just adds a zero. " <> n other <> " becomes " <> n result <> ".")
    1 -> say
      ("Vezes 1 não muda nada, continua " <> n other <> ".")
      ("Times 1 changes nothing, it stays " <> n other <> ".")
    2 -> say
      ("Vezes 2 é o dobro. " <> n other <> " + " <> n other <> " = " <> n result <> ".")
      ("Times 2 is the double. " <> n other <> " + " <> n other <> " = " <> n result <> ".")
    5 -> say
      ("Vezes 5 é a metade de vezes 10. Metade de " <> n (other * 10) <> " é " <> n result <> ".")
      ("Times 5 is half of times 10. Half of " <> n (other * 10) <> " is " <> n result <> ".")
    9 -> say
      ("Vezes 9 é vezes 10 menos uma vez. " <> n (other * 10) <> " − " <> n other <> " = " <> n result <> ".")
      ("Times 9 is times 10 minus one. " <> n (other * 10) <> " − " <> n other <> " = " <> n result <> ".")
    4 -> say
      ("Vezes 4 é dobrar duas vezes. " <> n other <> ", " <> n (2 * other) <> ", " <> n result <> ".")
      ("Times 4 is doubling twice. " <> n other <> ", " <> n (2 * other) <> ", " <> n result <> ".")
    8 -> say
      ("Vezes 8 é dobrar três vezes. " <> n other <> ", " <> n (2 * other) <> ", " <> n (4 * other) <> ", " <> n result <> ".")
      ("Times 8 is doubling three times. " <> n other <> ", " <> n (2 * other) <> ", " <> n (4 * other) <> ", " <> n result <> ".")
    3 -> say
      ("Vezes 3 é o dobro mais uma vez. " <> n (2 * other) <> " + " <> n other <> " = " <> n result <> ".")
      ("Times 3 is the double plus one more. " <> n (2 * other) <> " + " <> n other <> " = " <> n result <> ".")
    6 -> say
      ("Vezes 6 é vezes 5 mais uma vez. " <> n (5 * other) <> " + " <> n other <> " = " <> n result <> ".")
      ("Times 6 is times 5 plus one more. " <> n (5 * other) <> " + " <> n other <> " = " <> n result <> ".")
    _ -> say
      ("Vezes 7 é vezes 5 mais o dobro. " <> n (5 * other) <> " + " <> n (2 * other) <> " = " <> n result <> ".")
      ("Times 7 is times 5 plus the double. " <> n (5 * other) <> " + " <> n (2 * other) <> " = " <> n result <> ".")

  plus a b
    | a == b = say
        ("Dobro de " <> n a <> " é " <> n result <> ".")
        ("Double " <> n a <> " is " <> n result <> ".")
    | a == 9 || b == 9 =
        let
          other = if a == 9 then b else a
        in
          say
            ("Somar 9 é somar 10 e tirar 1. " <> n other <> " + 10 = " <> n (other + 10) <> ", menos 1 dá " <> n result <> ".")
            ("Adding 9 is adding 10 and taking 1 away. " <> n other <> " + 10 = " <> n (other + 10) <> ", minus 1 is " <> n result <> ".")
    | a - b == 1 || b - a == 1 =
        let
          small = min a b
        in
          say
            ("Use o dobro. " <> n small <> " + " <> n small <> " = " <> n (2 * small) <> ", mais 1 dá " <> n result <> ".")
            ("Use the double. " <> n small <> " + " <> n small <> " = " <> n (2 * small) <> ", plus 1 is " <> n result <> ".")
    | a + b > 10 && max a b < 10 =
        let
          big = max a b
          small = min a b
          gap = 10 - big
        in
          say
            ("Complete o 10 primeiro. " <> n big <> " + " <> n gap <> " = 10, sobram " <> n (small - gap) <> ", dá " <> n result <> ".")
            ("Make 10 first. " <> n big <> " + " <> n gap <> " = 10, " <> n (small - gap) <> " left over, so " <> n result <> ".")
    | otherwise = say
        ("Comece pelo maior e conte " <> n (min a b) <> " para frente. " <> n (max a b) <> ", depois " <> n result <> ".")
        ("Start from the bigger one and count " <> n (min a b) <> " up. " <> n (max a b) <> ", then " <> n result <> ".")

  minus a b
    | b == 9 && a > 10 = say
        ("Tirar 9 é tirar 10 e devolver 1. " <> n a <> " − 10 = " <> n (a - 10) <> ", mais 1 dá " <> n result <> ".")
        ("Taking 9 is taking 10 and giving 1 back. " <> n a <> " − 10 = " <> n (a - 10) <> ", plus 1 is " <> n result <> ".")
    | otherwise = say
        ("Pense ao contrário. Quanto falta de " <> n b <> " até " <> n a <> "? " <> n b <> " + " <> n result <> " = " <> n a <> ".")
        ("Think backwards. How far from " <> n b <> " to " <> n a <> "? " <> n b <> " + " <> n result <> " = " <> n a <> ".")

  square base
    | base <= 10 = say
        (n base <> "² é " <> n base <> " × " <> n base <> ", que dá " <> n result <> ".")
        (n base <> "² is " <> n base <> " × " <> n base <> ", which is " <> n result <> ".")
    | base == 20 = say
        "20² é 2 × 2 com dois zeros, 400."
        "20² is 2 × 2 with two zeros, 400."
    | otherwise =
        let
          unit = base `mod` 10
        in
          say
            ("De 11 a 19, some o número com a unidade, ponha um zero e some o quadrado da unidade. " <> n base <> " + " <> n unit <> " = " <> n (base + unit) <> ", vira " <> n ((base + unit) * 10) <> ", mais " <> n (unit * unit) <> " dá " <> n result <> ".")
            ("From 11 to 19, add the ones digit, put a zero, then add the ones squared. " <> n base <> " + " <> n unit <> " = " <> n (base + unit) <> ", becomes " <> n ((base + unit) * 10) <> ", plus " <> n (unit * unit) <> " is " <> n result <> ".")

  complement part whole = let step = whole / 10 in pieces part whole step

  pieces part whole step
    | whole == 10 = say
        ("Os pares que dão 10 são 1 e 9, 2 e 8, 3 e 7, 4 e 6, 5 e 5.")
        ("The pairs that make 10 are 1 and 9, 2 and 8, 3 and 7, 4 and 6, 5 and 5.")
    | part `mod` step == 0 = say
        ("Conte de " <> n step <> " em " <> n step <> ". De " <> n part <> " até " <> n whole <> " faltam " <> n result <> ".")
        ("Count by " <> n step <> "s. From " <> n part <> " to " <> n whole <> " is " <> n result <> ".")
    | (part / step + 1) * step == whole = say
        ("Falta pouco para " <> n whole <> ". " <> n part <> " + " <> n result <> " = " <> n whole <> ".")
        ("Almost " <> n whole <> ". " <> n part <> " + " <> n result <> " = " <> n whole <> ".")
    | otherwise =
        let
          round = (part / step + 1) * step
        in
          say
            ("Vá até a próxima " <> (if step == 10 then "dezena" else "centena") <> " e depois até " <> n whole <> ". " <> n part <> " + " <> n (round - part) <> " = " <> n round <> ", e " <> n round <> " + " <> n (whole - round) <> " = " <> n whole <> ". Total " <> n result <> ".")
            ("Go up to the next " <> (if step == 10 then "ten" else "hundred") <> ", then to " <> n whole <> ". " <> n part <> " + " <> n (round - part) <> " = " <> n round <> ", and " <> n round <> " + " <> n (whole - round) <> " = " <> n whole <> ". Total " <> n result <> ".")

  percent share base = case share of
    10 -> say
      ("10% é dividir por 10. Tire um zero de " <> n base <> " e fica " <> n result <> ".")
      ("10% is dividing by 10. Drop a zero from " <> n base <> " and get " <> n result <> ".")
    50 -> say
      ("50% é a metade. Metade de " <> n base <> " é " <> n result <> ".")
      ("50% is half. Half of " <> n base <> " is " <> n result <> ".")
    25 -> say
      ("25% é a metade da metade. " <> n base <> ", " <> n (base / 2) <> ", " <> n result <> ".")
      ("25% is half of half. " <> n base <> ", " <> n (base / 2) <> ", " <> n result <> ".")
    20 -> say
      ("20% é dividir por 5. " <> n base <> " ÷ 5 = " <> n result <> ".")
      ("20% is dividing by 5. " <> n base <> " ÷ 5 = " <> n result <> ".")
    _ -> say
      ("5% é a metade de 10%. 10% de " <> n base <> " é " <> n (base / 10) <> ", metade dá " <> n result <> ".")
      ("5% is half of 10%. 10% of " <> n base <> " is " <> n (base / 10) <> ", half is " <> n result <> ".")

powerOf :: Int -> Int -> Int
powerOf base power = Array.foldl (\total _ -> total * base) 1 (Array.range 1 power)

samples :: Drill -> Array Fact
samples drill = map (\{ row, step } -> { drill, row, step }) case drill of
  Multiply -> [ { row: 9, step: 7 }, { row: 5, step: 8 }, { row: 8, step: 6 }, { row: 7, step: 8 } ]
  Add -> [ { row: 9, step: 6 }, { row: 8, step: 5 }, { row: 7, step: 6 } ]
  Subtract -> [ { row: 9, step: 6 }, { row: 8, step: 5 } ]
  Divide -> [ { row: 8, step: 7 }, { row: 6, step: 9 } ]
  Squares -> [ { row: 2, step: 3 }, { row: 2, step: 10 } ]
  Roots -> [ { row: 2, step: 2 } ]
  Powers -> [ { row: 2, step: 8 }, { row: 3, step: 4 } ]
  Complements -> [ { row: 10, step: 3 }, { row: 100, step: 6 }, { row: 1000, step: 2 } ]
  Doubles -> [ { row: 3, step: 7 } ]
  Halves -> [ { row: 3, step: 7 }, { row: 4, step: 3 } ]
  Percents -> [ { row: 10, step: 4 }, { row: 25, step: 5 }, { row: 20, step: 4 }, { row: 5, step: 6 } ]
