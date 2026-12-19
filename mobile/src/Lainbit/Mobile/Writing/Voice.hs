module Lainbit.Mobile.Writing.Voice
  ( voice
  , playback
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Editor (Line (..))
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model (Model (..))
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Tape (Listening (..), State (..), Step (..), Tape (speed), stateOf)
import Lainbit.Mobile.Tokens hiding (line)
import Lainbit.Mobile.Writing.Block
import Lainbit.Mobile.Writing.Caption
import Lainbit.Moment (clock)
import Lainbit.Picture (Picture (..))
import Native.View

voice :: Block -> Picture -> [Attr Model.Msg] -> View Model.Msg
voice block sound placing
  | block.isRead = playback block.model sound placing
  | otherwise =
      framed
        placing
        [ bar block.model sound.source True
        , row
            [keyed "foot", gap 8]
            [ case block.line.field of
                Just writing -> captioning block writing sound.caption (grow : room)
                Nothing
                  | T.null sound.caption ->
                      told "Legenda" ([grow, alpha 0.6, reached block sound.caption] <> room)
                  | otherwise -> told sound.caption ([grow, reached block sound.caption] <> room)
            , stack
                [ keyed "drop"
                , width 32
                , height 32
                , onTap (Model.Taping (Discard block.page block.line.key sound.source))
                ]
                [icon "trash" 16 muted [keyed "trash", place Middle Middle]]
            ]
        ]

playback :: Model -> Picture -> [Attr Model.Msg] -> View Model.Msg
playback model sound placing =
  framed
    placing
    (bar model sound.source False : [told sound.caption room | not (T.null sound.caption)])

framed :: [Attr msg] -> [View msg] -> View msg
framed placing = column ([keyed "voice", gap 4] <> placing)

room :: [Attr msg]
room = [padding 2 10 2 10]

bar :: Model -> Text -> Bool -> View Model.Msg
bar model source isEditable =
  row
    ( [keyed source, wide, least 60, padding 9 14 9 10, corner radius.bar, fill panel, gap 12]
        <> [awake | isLive]
    )
    $ case state of
      Asking -> [note "Esperando o microfone..."]
      Recording passed ->
        [ mainButton "stop" danger (rgb 0x2a0f08) [motion [pulse Squeeze, pulse Flatten]] Cease
        , label ([keyed "live", grow, single, ink foreground] <> body 600 16) "Gravando"
        , time passed
        ]
      Ready listening total ->
        [ mainButton (if listening.isMoving then "pause" else "play") accent darkInk [] (PlayOrRest source)
        , slider
            [ keyed "track"
            , grow
            , tint accent
            , ink rim
            , padding 12 8 12 8
            , onDrag (Model.Taping . Seek source . (/ 1000) . fromIntegral)
            ]
            (thousandths (min total listening.at))
            (thousandths total)
        , time (if listening.at > 0 then listening.at else total)
        , label
            ( [ keyed "speed"
              , width 46
              , padding 5 8 5 8
              , centered
              , single
              , ink muted
              , onTap (Model.Taping Quicken)
              ]
                <> body 700 13
            )
            (paced model.tape.speed)
        ]
      Refused ->
        note "A gravação não começou. Libere o microfone nas configurações do celular e tente de novo."
          : again
      Gone -> note "Este áudio não está neste aparelho" : again
  where
    state = stateOf source model.tape
    isLive = case state of
      Recording _ -> True
      _ -> False
    thousandths = round . (* 1000) :: Double -> Int
    pulse axis =
      Tween {axis, values = [1, 0.92, 1], seconds = 1.6, elapsed = 0, curve = easing, cycle = Looping}
    note = label ([keyed "note", grow, ink muted] <> captionType)
    again =
      [ row
          [ keyed "again"
          , hug
          , padding 7 12 7 12
          , corner radius.card
          , gap 6
          , fill accent
          , onTap (Model.Taping (Retake source))
          ]
          [ icon "microphone" 16 darkInk [keyed "microphone"]
          , label ([keyed "text", single, ink darkInk] <> body 600 14) "Gravar"
          ]
      | isEditable
      ]

mainButton :: Text -> Color -> Color -> [Attr Model.Msg] -> Step -> View Model.Msg
mainButton shape color letters attrs doing =
  stack
    ([keyed ("main-" <> shape), fill color, onTap (Model.Taping doing)] <> circle 42 <> attrs)
    [icon shape 20 letters [keyed "icon", place Middle Middle]]

time :: Double -> View msg
time seconds =
  label ([keyed "time", single, ink muted] <> body 400 14) (clock (floor seconds))

paced :: Double -> Text
paced speed = T.replace "." "," (T.replace ".0" "" (T.pack (show speed))) <> "x"
