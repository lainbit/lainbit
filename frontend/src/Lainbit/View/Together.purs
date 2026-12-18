module Lainbit.View.Together (mkTogether) where

import Prelude

import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Timer (setTimeout)
import Lainbit.Dom.Element (box, byId)
import Lainbit.Global (copyText)
import Lainbit.Language (isBrazilian)
import Lainbit.Route (Route(..), addressOf, navigate)
import Lainbit.Stage as Stage
import Lainbit.Together.Room as Room
import Lainbit.Together.Session as Session
import Lainbit.Together.Store (Outcome(..))
import Lainbit.Together.Store as Store
import Lainbit.Types (Topic)
import Lainbit.View.Together.Dock (mkDock)
import Lainbit.View.Together.Film (mkFilm)
import Lainbit.View.Together.Grove (mkGrove)
import Lainbit.View.Together.Lobby (mkLobby)
import Lainbit.View.Together.Modal (mkModal)
import Lainbit.View.Together.Question (mkQuestion)
import Lainbit.View.Together.Scene (Mode(..), mkDoing, modeOf, scene, sceneId)
import Lainbit.View.Together.Screen (mkScreen)
import Lainbit.Words.Together (words)
import React.Basic (empty, keyed)
import React.Basic.DOM as R
import React.Basic.Hooks (Component, component, useEffect, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React

type Props = { code :: String, topics :: Array Topic, today :: String, touch :: Effect Unit }

type View = { outcome :: Outcome, moment :: Number, isAway :: Boolean }

look :: Effect View
look = do
  outcome <- Store.current
  moment <- Store.now
  isAway <- byId sceneId >>= maybe (pure false) (map (\{ bottom } -> bottom < 160.0) <<< box)
  pure { outcome, moment, isAway }

modeIn :: View -> Mode
modeIn { outcome } = case outcome of
  Inside session -> modeOf session
  _ -> Island

mkTogether :: Component Props
mkTogether = do
  question <- mkQuestion
  modal <- mkModal
  lobby <- mkLobby
  dock <- mkDock
  doing <- mkDoing
  screen <- mkScreen
  grove <- mkGrove
  film <- mkFilm
  component "Together" \{ code, topics, today, touch } -> React.do
    view /\ setView <- useState' Nothing
    copied /\ setCopied <- useState' false
    link /\ setLink <- useState' ""
    isAsking /\ setAsking <- useState' false

    useEffectOnce do
      start <- look
      setView (Just start)
      lastMode <- Ref.new (modeIn start)
      isMoving <- Ref.new false
      let
        show' seen = do
          Ref.write (modeIn seen) lastMode
          setView (Just seen)

        refresh = do
          seen <- look
          before <- Ref.read lastMode
          if modeIn seen == before then show' seen
          else do
            Ref.write true isMoving
            Stage.present do
              Ref.write false isMoving
              look >>= show'
      Store.listen (Ref.read isMoving >>= flip unless refresh)

    useEffect code do
      addressOf (Together code) >>= setLink
      found <- Store.current
      case found of
        Inside session | code == "" -> navigate (Together session.code)
        _ -> pure unit
      pure (pure unit)

    let
      invite = do
        copyText link
        setCopied true
        void (setTimeout 2500 (setCopied false))

      quit = do
        Session.quit
        navigate (Together "")

      inside { moment, isAway } session =
        let
          { room } = session
          canAsk = isBrazilian && (isJust room.sheet || not (Array.null topics))
          isWaiting = canAsk && maybe false (\sheet -> not sheet.shown && isNothing (Room.pickOf sheet room.me)) room.sheet
          ask = setAsking true
        in
          R.div
            { className: "together"
            , children:
                [ scene
                    { session
                    , moment
                    , invite
                    , copied
                    , link
                    , quit
                    , grove
                    , film
                    , question: if canAsk then Just { isWaiting, open: ask } else Nothing
                    , doing: keyed room.me.doing (doing { saved: room.me.doing })
                    , shown: case Room.presenter room of
                        Just { id, card } -> (\stream -> screen { name: card.name, tone: card.tone, isMine: id == room.self, stream }) <$> Map.lookup id session.pictures
                        Nothing -> Nothing
                    }
                , dock { room, moment, isAway, answer: if isWaiting then Just ask else Nothing }
                , if canAsk && isAsking then modal { label: words.question, close: setAsking false, content: question { room, topics, today, touch } } else empty
                ]
            }

    pure case view of
      Nothing -> empty
      Just seen -> case seen.outcome of
        Inside session | session.code == code -> inside seen session
        Inside _ | code == "" -> empty
        Inside _ -> lobby { code, full: false, elsewhere: true }
        Refused refused -> lobby { code, full: refused == code, elsewhere: false }
        Outside -> lobby { code, full: false, elsewhere: false }
