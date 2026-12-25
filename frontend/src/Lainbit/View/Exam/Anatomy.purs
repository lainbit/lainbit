module Lainbit.View.Exam.Anatomy (mkAnatomy) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldMap, for_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Nullable (Nullable, null)
import Data.String (Pattern(..), contains, split, stripPrefix, stripSuffix, toLower)
import Effect (Effect)
import Effect.Aff (attempt, launchAff_)
import Effect.Class (liftEffect)
import Effect.Random (randomInt)
import Effect.Ref as Ref
import Foreign.Object as Object
import Lainbit.Anatomy (Part, Viewer)
import Lainbit.Anatomy as Anatomy
import Lainbit.Anatomy.Map (Chart, loadChart, mkFigures, thumb)
import Lainbit.Anatomy.Organs (insides, journey, layers, organ)
import Lainbit.Anatomy.Practice (Miss)
import Lainbit.Anatomy.Practice as Practice
import Lainbit.Anatomy.Regions (groups, mainBones, mainMuscles, mainRegions, region, regions)
import Lainbit.Route (Corner(..), Route(..), href)
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.DOM.SVG as Svg
import React.Basic.DOM.Events (targetChecked, targetValue)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (Component, component, readRef, readRefMaybe, useEffect, useEffectAlways, useEffectOnce, useRef, useState, useState', writeRef, (/\))
import React.Basic.Hooks as React
import Web.DOM (Node)
import Web.DOM.Element as Element

type Score = { right :: Int, total :: Int, missed :: Array Miss }

type Hunt = { asked :: String, answer :: String, score :: Score }

type Quiz = { asked :: Part, naming :: Boolean, options :: Array String, answer :: String, score :: Score }

type Summary = { spatial :: Boolean, score :: Score }

fresh :: Score
fresh = { right: 0, total: 0, missed: [] }

scored :: Miss -> Boolean -> Score -> Score
scored miss right score =
  { right: if right then score.right + 1 else score.right
  , total: score.total + 1
  , missed: if right then score.missed else Array.snoc score.missed miss
  }

bare :: String -> String
bare name = fromMaybe name (Array.findMap (\side -> stripSuffix (Pattern side) name) [ " direito", " direita", " esquerdo", " esquerda" ])

mkAnatomy :: Component { touch :: Effect Unit }
mkAnatomy = do
  bodyMap <- mkFigures
  component "Anatomy" \{ touch } -> React.do
    stageRef <- useRef (null :: Nullable Node)
    latest <- useRef ((\_ -> pure unit) :: String -> Effect Unit)
    viewer /\ setViewer <- useState' (Nothing :: Maybe Viewer)
    failed /\ setFailed <- useState' false
    shown /\ setShown <- useState [ "body", "digestive" ]
    picked /\ setPicked <- useState' ""
    step /\ setStep <- useState' (-1)
    quiz /\ setQuiz <- useState' (Nothing :: Maybe Quiz)
    within /\ setWithin <- useState' ""
    atlas /\ setAtlas <- useState' true
    area /\ setArea <- useState' ""
    peeking /\ setPeeking <- useState' false
    back /\ setBack <- useState' false
    hunt /\ setHunt <- useState' (Nothing :: Maybe Hunt)
    flat /\ setFlat <- useState' true
    muscle /\ setMuscle <- useState' ""
    query /\ setQuery <- useState' ""
    solo /\ setSolo <- useState' false
    essential /\ setEssential <- useState' true
    tab /\ setTab <- useState' "Perna"
    chart /\ setChart <- useState' (Nothing :: Maybe Chart)
    book /\ setBook <- useState' (Object.empty :: Practice.Book)
    day /\ setDay <- useState' 0
    summary /\ setSummary <- useState' (Nothing :: Maybe Summary)
    previous <- useRef ""

    useEffectOnce do
      launchAff_ (loadChart >>= (liftEffect <<< setChart))
      Practice.load >>= setBook
      Practice.today >>= setDay
      pure (pure unit)

    useEffectOnce do
      alive <- Ref.new true
      mounted <- Ref.new Nothing
      node <- readRefMaybe stageRef
      for_ (node >>= Element.fromNode) \element -> launchAff_ do
        outcome <- attempt
          ( Anatomy.mount element \id -> do
              now <- readRef latest
              now id
          )
        liftEffect case outcome of
          Left _ -> setFailed true
          Right found -> Ref.read alive >>= if _ then Ref.write (Just found) mounted *> setViewer (Just found) else Anatomy.dispose found
      pure do
        Ref.write false alive
        Ref.read mounted >>= flip for_ Anatomy.dispose

    let
      isolating = solo && maybe true (const false) hunt && step < 0 && within == "" && maybe true (const false) quiz

      visible
        | within /= "" = [ within ]
        | atlas = if peeking || isolating then [ "body", "skeletal", "muscular" ] else [ "body" ]
        | otherwise = shown

      mapping = atlas && within == ""

      glowing = if mapping then maybe area (\h -> if h.answer == "" then "" else h.asked) hunt else ""

      here = region area

      glowingArea = maybe area (\h -> if h.answer == "" then "" else h.asked) hunt

      under = case here of
        Just found | mapping && peeking -> map _.id (Array.filter (\part -> (part.system == "muscular" && Array.elem (bare part.name) found.muscles) || (part.system == "skeletal" && Array.elem (bare part.name) found.bones)) (foldMap Anatomy.parts viewer))
        _ -> []

    let
      brief name = fromMaybe name (Array.head (split (Pattern ",") (bare name)))

      matter part
        | not essential = true
        | part.system == "muscular" = Array.elem (brief part.name) mainMuscles
        | part.system == "skeletal" = Array.elem (bare part.name) mainBones
        | otherwise = true

      offered = if essential then Array.filter (\item -> Array.elem item.id mainRegions) regions else regions

      muscleNames item = if essential then Array.nub (Array.filter (\name -> Array.elem name mainMuscles) (map brief item.muscles)) else item.muscles

      boneNames item = if essential then Array.filter (\name -> Array.elem name mainBones) item.bones else item.bones

    let
      targets
        | mapping && muscle /= "" = Array.filter (\part -> part.system == "muscular" && brief part.name == brief muscle) (foldMap Anatomy.parts viewer)
        | mapping = case here of
            Just found -> Array.filter (\part -> (part.system == "muscular" && Array.elem (brief part.name) (map brief (muscleNames found))) || (part.system == "skeletal" && Array.elem (bare part.name) (boneNames found))) (foldMap Anatomy.parts viewer)
            Nothing -> []
        | otherwise = Array.filter (\part -> part.id == picked) (foldMap Anatomy.parts viewer)

      alone = if isolating && not (mapping && flat) then map _.id targets else []

      named label = map _.id (Array.filter (\part -> bare part.name == label) (foldMap Anatomy.parts viewer))

      judged = case quiz, hunt of
        Just q, _ | q.answer /= "" -> { right: named (bare q.asked.name), wrong: if q.answer == bare q.asked.name then [] else named q.answer }
        _, Just h | h.answer /= "" -> { right: [ h.asked ], wrong: if h.answer == h.asked then [] else [ h.answer ] }
        _, _ -> { right: [], wrong: [] }

    useEffect { ready: maybe false (const true) viewer, visible, glowing, under, alone, mapping, essential, picked, step, asked: map (\q -> q.asked.id <> q.answer) quiz, judged } do
      for_ viewer \found -> do
        for_ regions \item -> Anatomy.name found item.id item.name
        Anatomy.map found mapping glowing
        Anatomy.show found visible
        Anatomy.hints found (maybe true (const false) quiz)
        Anatomy.select found case quiz of
          Just q
            | q.answer /= "" && q.answer /= bare q.asked.name -> ""
            | q.naming || q.answer /= "" -> q.asked.id
            | otherwise -> ""
          Nothing -> picked
        Anatomy.judge found judged.right judged.wrong
        Anatomy.travel found step
        Anatomy.mark found under
        Anatomy.isolate found alone
        Anatomy.hide found (map _.id (Array.filter (not <<< matter) (Anatomy.parts found)))
      pure (pure unit)

    let
      listed = foldMap Anatomy.parts viewer

      partOf id = Array.find (\part -> part.id == id) listed

      stop = Array.index journey step

      chosen = partOf (maybe picked _.organ stop)

      info = chosen >>= (organ <<< _.kind)

      pool = Array.filter (\part -> part.quiz && Array.elem part.system visible && matter part) listed

      enter id = do
        setSummary Nothing
        setQuiz Nothing
        setStep (-1)
        setPicked ""
        setWithin id

      inner = Array.find (\found -> found.id == within) insides

      toggle id = setShown \now -> if Array.elem id now then Array.delete id now else Array.snoc now id

      start :: Effect Unit
      start = do
        setWithin ""
        setShown \now -> if Array.elem "digestive" now then now else Array.snoc now "digestive"
        setPicked ""
        setStep 0

      keyOf part = Practice.partKey part.kind (bare part.name)

      draw :: Array String -> Effect (Maybe Int)
      draw keys = do
        before <- readRef previous
        let other = Array.filter (_ /= before) keys
        chosenAt <- Practice.pick day book other
        let key = chosenAt >>= Array.index other
        for_ key (writeRef previous)
        pure (key >>= \found -> Array.elemIndex found keys)

      ask :: Score -> Effect Unit
      ask score = do
        when (Array.length pool >= 4) do
          at <- draw (map keyOf pool)
          naming <- (_ == 0) <$> randomInt 0 1
          for_ (at >>= Array.index pool) \asked -> do
            setSummary Nothing
            let
              others = Array.delete (bare asked.name) (Array.nub (map (bare <<< _.name) pool))
            from <- randomInt 0 (max 0 (Array.length others - 3))
            place <- randomInt 0 3
            let
              wrong = Array.slice from (from + 3) others
              options = fromMaybe wrong (Array.insertAt (min place (Array.length wrong)) (bare asked.name) wrong)
            setPicked ""
            setStep (-1)
            setQuiz (Just { asked, naming, options, answer: "", score })

      remember miss right = do
        Practice.record miss right >>= setBook
        unless right touch

      reply q given = do
        let
          miss = { key: keyOf q.asked, label: bare q.asked.name }
          right = given == miss.label
        setQuiz (Just q { answer = given, score = scored miss right q.score })
        remember miss right

      look isBack = do
        setBack isBack
        for_ viewer \found -> Anatomy.face found isBack

      pickArea id = do
        setSolo false
        setMuscle ""
        setQuery ""
        setArea id
        setPeeking false
        for_ (region id) \found -> look found.back

      seek score = do
        setMuscle ""
        at <- draw (map (Practice.zoneKey <<< _.id) offered)
        for_ (at >>= Array.index offered) \item -> do
          setSummary Nothing
          setArea ""
          setPeeking false
          setHunt (Just { asked: item.id, answer: "", score })

      switch toAtlas = do
        setSolo false
        setAtlas toAtlas
        setMuscle ""
        setHunt Nothing
        setSummary Nothing
        setPeeking false
        setArea ""
        look false
        enter ""

      tappedZone id = case hunt of
        Just h
          | h.answer == "" -> do
              let miss = { key: Practice.zoneKey h.asked, label: areaName h.asked }
              setHunt (Just h { answer = id, score = scored miss (id == h.asked) h.score })
              remember miss (id == h.asked)
              for_ (region h.asked) \found -> look found.back
          | otherwise -> pure unit
        Nothing -> do
          setMuscle ""
          setArea id
          setPeeking false

      tapped id = case stripPrefix (Pattern "zone:") id of
        Just zone -> tappedZone zone
        Nothing -> unless mapping (chose id)

      chose id = case quiz of
        Just q
          | not q.naming && q.answer == "" -> for_ (partOf id) (reply q <<< bare <<< _.name)
          | otherwise -> pure unit
        Nothing -> do
          setStep (-1)
          setPicked id

      button className label action = R.button { type: "button", className, onClick: handler_ action, children: [ R.text label ] }

      card children = R.div { className: "anatomy-card", children }

      actions children = R.div { className: "anatomy-actions", children }

      mark q option
        | q.answer == "" = ""
        | option == bare q.asked.name = " is-right"
        | option == q.answer = " is-wrong"
        | otherwise = ""

      verdict right title text = R.div
        { className: "anatomy-verdict " <> if right then "is-right" else "is-wrong"
        , role: "status"
        , children: [ R.strong_ [ R.text title ], R.span_ [ R.text text ] ]
        }

      next score again = if score.total < Practice.round then button "button" "Próxima" (again score) else empty

      finish spatial score =
        if score.total < Practice.round then empty
        else button "button" "Ver resumo" do
          setQuiz Nothing
          setHunt Nothing
          setPicked ""
          setMuscle ""
          setArea ""
          setSummary (Just { spatial, score })

      progress score = R.p { className: "anatomy-count", children: [ R.text ("Acertos: " <> show score.right <> " de " <> show score.total <> ", rodada de " <> show Practice.round) ] }

      revisit miss =
        case stripPrefix (Pattern "zone:") miss.key of
          Just zone -> pickArea zone
          Nothing -> for_ (Array.find (\part -> keyOf part == miss.key) listed) \part -> setPicked part.id

      recap done = card
        [ R.p { className: "anatomy-count", children: [ R.text "Fim da rodada" ] }
        , R.h2_ [ R.text (show done.score.right <> " de " <> show done.score.total <> " certas") ]
        , if Array.null done.score.missed then R.p_ [ R.text "Nenhum erro. Boa!" ]
          else React.fragment
            [ R.p_ [ R.text "Toque para rever na figura. O que você errou volta mais vezes no treino e entra no Revisar." ]
            , R.div
                { className: "anatomy-tags"
                , children: Array.nubEq done.score.missed <#> \miss -> R.button { key: miss.key, type: "button", className: "anatomy-tag", onClick: handler_ (revisit miss), children: [ R.text miss.label ] }
                }
            ]
        , actions
            [ button "button" "Outra rodada" (if done.spatial then seek fresh else ask fresh)
            , button "quiet" "Fechar" (setSummary Nothing)
            ]
        ]

      training q = card
        [ progress q.score
        , if q.answer == "" then empty
          else if q.answer == bare q.asked.name then verdict true "Certo!" (q.answer <> " está em verde.")
          else verdict false "Não foi dessa vez" ("O certo é " <> bare q.asked.name <> ", em verde. Em vermelho está " <> q.answer <> ", que você marcou.")
        , R.h2_ [ R.text (if q.naming then "Que parte está acesa?" else "Toque em: " <> bare q.asked.name) ]
        , if q.naming then R.div
            { className: "anatomy-options"
            , children: q.options <#> \option -> R.button
                { key: option
                , type: "button"
                , className: "anatomy-option" <> mark q option
                , disabled: q.answer /= ""
                , onClick: handler_ (reply q option)
                , children: [ R.text option ]
                }
            }
          else empty
        , actions
            [ if q.answer == "" then empty else next q.score ask
            , if q.answer == "" then empty else finish false q.score
            , button "quiet" "Encerrar treino" (setQuiz Nothing)
            ]
        ]

      walking found = card
        [ R.p { className: "anatomy-count", children: [ R.text ("Passo " <> show (step + 1) <> " de " <> show (Array.length journey)) ] }
        , R.h2_ [ R.text found.title ]
        , R.p_ [ R.text found.text ]
        , actions
            [ if step > 0 then button "quiet" "Voltar" (setStep (step - 1)) else empty
            , if step + 1 < Array.length journey then button "button" "Próximo" (setStep (step + 1)) else empty
            , button "quiet" "Encerrar" (setStep (-1))
            ]
        ]

      exploring = card case chosen of
        Just part ->
          [ R.h2_ [ R.text part.name ]
          , foldMap (\found -> R.p_ [ R.text found.does ]) info
          , foldMap (\_ -> R.h3_ [ R.text "E se falhar?" ]) info
          , foldMap (\found -> R.p_ [ R.text found.fails ]) info
          , actions
              [ button "button" (if solo then "Mostrar o corpo" else "Isolar") (setSolo (not solo))
              , button "quiet" "Ver tudo" do
                  setSolo false
                  setPicked ""
              ]
          ]
        Nothing | Just found <- inner ->
          [ R.h2_ [ R.text found.title ]
          , R.p_ [ R.text found.text ]
          , actions [ button "button" "Treinar nomes" (ask fresh), button "quiet" "Voltar ao corpo" (enter "") ]
          ]
        Nothing ->
          [ R.h2_ [ R.text "Toque em uma parte" ]
          , R.p_ [ R.text "Gire o corpo arrastando e aproxime com a rolagem ou com dois dedos." ]
          , actions [ button "button" "Treinar nomes" (ask fresh), button "quiet" "Seguir o alimento" start ]
          ]

      drawn = mapping && flat

      pickMuscle name = do
        setMuscle name
        setPeeking false
        setArea (maybe "" _.id (Array.find (\found -> Array.elem (brief name) (map brief found.muscles)) regions))

      areaName id = maybe "" _.name (region id)

      chips title names pick
        | Array.null names = empty
        | otherwise = R.div
            { className: "anatomy-listing"
            , children:
                [ R.h3_ [ R.text title ]
                , R.div
                    { className: "anatomy-tags"
                    , children: names <#> \item -> pick item
                    }
                ]
            }

      isolator
        | drawn = button "button" "Isolar em 3D" do
            setSolo true
            setFlat false
        | otherwise = button "button" (if solo then "Mostrar o corpo" else "Isolar") (setSolo (not solo))

      muscleTag item = R.button
        { key: item
        , type: "button"
        , className: "anatomy-tag" <> if muscle == item then " is-active" else ""
        , onClick: handler_ (setMuscle (if muscle == item then "" else item))
        , children: [ R.text item ]
        }

      boneTag item = R.span { key: item, className: "anatomy-tag is-bone", children: [ R.text item ] }

      pill key label active action = R.button
        { key
        , type: "button"
        , className: "anatomy-pill" <> if active then " is-active" else ""
        , onClick: handler_ action
        , children: [ R.text label ]
        }

      figurine side zones = maybe empty (\sheet -> thumb sheet side zones) chart

      zonesOf group = map _.id (Array.filter (\item -> item.group == group) offered)

      partTile group = R.button
        { key: group
        , type: "button"
        , className: "anatomy-part" <> if tab == group then " is-active" else ""
        , onClick: handler_ (setTab group)
        , children: [ figurine false (zonesOf group), R.span_ [ R.text (short group) ] ]
        }

      system layer = R.button
        { key: layer.id
        , type: "button"
        , className: "anatomy-system is-" <> layer.id <> if within == "" && Array.elem layer.id shown then " is-active" else ""
        , onClick: handler_ (if within == "" then toggle layer.id else enter "")
        , children: [ R.text layer.label ]
        }

      segment children = R.div { className: "anatomy-segment", children }

      short group = if group == "Cabeça e pescoço" then "Cabeça" else group

      wanted = toLower query

      matches item = if query == "" then item.group == tab else contains (Pattern wanted) (toLower item.name) || Array.any (contains (Pattern wanted) <<< toLower) item.muscles

      row item = R.button
        { key: item.id
        , type: "button"
        , className: "anatomy-row"
        , onClick: handler_ (pickArea item.id)
        , children:
            [ R.span { className: "anatomy-row-name", children: [ R.text item.name ] }
            , R.span { className: "anatomy-row-side", children: [ R.text (if item.back then "costas" else "frente") ] }
            ]
        }

      hits = Array.filter matches offered

      browse =
        [ R.input
            { className: "anatomy-search"
            , type: "search"
            , placeholder: "Buscar região ou músculo"
            , value: query
            , onChange: handler targetValue \value -> setQuery (fromMaybe "" value)
            }
        , if query == "" then R.div { className: "anatomy-parts", children: map partTile groups } else empty
        , R.div { className: "anatomy-rows", children: map row hits }
        , if Array.null hits then R.p { className: "anatomy-count", children: [ R.text "Nada com esse nome." ] } else empty
        , button "button anatomy-train" "Treinar onde fica" (seek fresh)
        ]

      regionPanel = case hunt of
        Just h -> card
          [ progress h.score
          , if h.answer == "" then empty
            else if h.answer == h.asked then verdict true "Certo!" (areaName h.asked <> " está em verde.")
            else verdict false "Não foi dessa vez" ("O certo está em verde. Em vermelho está " <> areaName h.answer <> ", onde você tocou.")
          , R.h2_ [ R.text ("Toque em: " <> areaName h.asked) ]
          , if h.answer == "" then R.p_ [ R.text "Vale tanto a figura da frente quanto a de costas." ] else empty
          , actions
              [ if h.answer == "" then empty else next h.score seek
              , if h.answer == "" then empty else finish true h.score
              , button "quiet" "Encerrar treino" (setHunt Nothing)
              ]
          ]
        Nothing -> case here of
          Just chosenArea -> card
            [ R.button { type: "button", className: "anatomy-back", onClick: handler_ (pickArea ""), children: [ R.text "Todas as regiões" ] }
            , R.div
                { className: "anatomy-title"
                , children: [ figurine chosenArea.back [ chosenArea.id ], R.h2_ [ R.text chosenArea.name ] ]
                }
            , R.p_ [ R.text chosenArea.where_ ]
            , chips "Músculos" (muscleNames chosenArea) muscleTag
            , chips "Ossos" (boneNames chosenArea) boneTag
            , actions
                [ isolator
                , if drawn || solo then empty else button "quiet" (if peeking then "Mostrar a pele" else "Ver por baixo da pele") (setPeeking (not peeking))
                ]
            ]
          Nothing
            | muscle /= "" -> card
                [ R.button { type: "button", className: "anatomy-back", onClick: handler_ (pickArea ""), children: [ R.text "Todas as regiões" ] }
                , R.h2_ [ R.text muscle ]
                , actions [ isolator ]
                ]
            | otherwise -> case summary of
                Just done | done.spatial -> recap done
                _ -> card browse

      systemsPanel = R.div
        { className: "anatomy-systems"
        , children:
            [ R.div { className: "anatomy-grid", children: map system layers }
            , R.div
                { className: "anatomy-tabs"
                , children: Array.cons (R.span { key: "inside", className: "anatomy-inside", children: [ R.text "Por dentro" ] }) $ insides <#> \inside -> pill inside.id inside.label (within == inside.id) (enter (if within == inside.id then "" else inside.id))
                }
            , case quiz, stop, chosen, summary of
                Just q, _, _, _ -> training q
                Nothing, Just found, _, _ -> walking found
                Nothing, Nothing, Nothing, Just done | not done.spatial -> recap done
                _, _, _, _ -> exploring
            ]
        }

      floater key icon label action = R.button
        { key
        , type: "button"
        , className: "anatomy-float"
        , onClick: handler_ action
        , children:
            [ Svg.svg { viewBox: "0 0 24 24", children: [ Svg.path { d: icon } ] }
            , R.text label
            ]
        }

      toolbar
        | not mapping = empty
        | otherwise = R.div
            { className: "anatomy-toolbar"
            , children:
                if flat then
                  [ floater "solid" "M12 3l8 4.5v9L12 21l-8-4.5v-9zM4 7.5l8 4.5 8-4.5M12 12v9" "Ver em 3D" (setFlat false) ]
                else
                  [ floater "turn" "M4 12a8 8 0 0 1 14-5.3M20 12a8 8 0 0 1-14 5.3M18 3v4h-4M6 21v-4h4" (if back then "Virar de frente" else "Virar de costas") (look (not back))
                  , floater "flat" "M9 4L3 6.5v13.5l6-2.5 6 2.5 6-2.5V4l-6 2.5zM9 4v13.5M15 6.5V20" "Mapa" (setFlat true)
                  ]
            }

    useEffectAlways do
      writeRef latest tapped
      pure (pure unit)

    pure $ R.div
      { className: "exam anatomy tone-lime"
      , children:
          [ R.header
              { className: "anatomy-head"
              , children:
                  [ R.h1_ [ R.text "Corpo humano" ]
                  , segment [ pill "atlas" "Regiões" atlas (switch true), pill "systems" "Sistemas e órgãos" (not atlas) (switch false) ]
                  , R.a { className: "quiet", href: href (Exam (Questions "biologia")), children: [ R.text "Treinar Biologia" ] }
                  ]
              }
          , R.div
              { className: "anatomy-body"
              , children:
                  [ R.div
                      { className: "anatomy-view" <> if drawn then " is-flat" else ""
                      , children:
                          [ toolbar
                          , if drawn then maybe empty (\sheet -> bodyMap { chart: sheet, marks: { area: glowingArea, areaName, muscle, essential: if essential then mainMuscles else [], lit: if muscle == "" && hunt == Nothing then maybe [] _.muscles here else [], hunting: hunt /= Nothing, right: if hunt == Nothing then "" else fromMaybe "" (Array.head judged.right), wrong: fromMaybe "" (Array.head judged.wrong), onArea: tappedZone, onMuscle: pickMuscle } }) chart else empty
                          , R.div
                              { className: "anatomy-stage"
                              , children:
                                  [ R.div { className: "anatomy-canvas", ref: stageRef }
                                  , if failed then R.p { className: "anatomy-wait", children: [ R.text "Não deu para abrir o modelo 3D neste aparelho." ] }
                                    else case viewer of
                                      Nothing -> R.p { className: "anatomy-wait", children: [ R.text "Carregando o corpo..." ] }
                                      Just _ -> empty
                                  ]
                              }
                          ]
                      }
                  , R.div
                      { className: "anatomy-panel"
                      , children:
                          [ if atlas then regionPanel else systemsPanel
                          , R.label
                              { className: "anatomy-essential"
                              , children:
                                  [ R.span_ [ R.text "Só o essencial para o vestibular" ]
                                  , R.input
                                      { type: "checkbox"
                                      , checked: essential
                                      , onChange: handler targetChecked \value -> do
                                          setMuscle ""
                                          setEssential (fromMaybe false value)
                                      }
                                  ]
                              }
                          ]
                      }
                  ]
              }
          , R.p
              { className: "anatomy-credit"
              , children:
                  [ R.text "Modelos de "
                  , R.a { href: "https://dbarchive.biosciencedbc.jp/en/bodyparts3d/lic.html", target: "_blank", rel: "noreferrer", children: [ R.text "BodyParts3D, © The Database Center for Life Science" ] }
                  , R.text ", licença CC BY 4.0, simplificados para o navegador."
                  ]
              }
          ]
      }
