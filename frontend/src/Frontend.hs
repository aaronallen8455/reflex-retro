{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE GADTs #-}
module Frontend
  ( frontend
  , module Main
  ) where

import           Obelisk.Frontend
import           Obelisk.Route
import           Obelisk.Route.Frontend
import           Obelisk.Generated.Static
import           Reflex.Dom.Core

import           Common.Route
import           Protocol
import           WebSocket (connectWebSocket)
import qualified Widget.Access as Access
import qualified Widget.Theme as Theme
import           Widget.Main as Main

-- | Where a board page is: waiting for the server, refused, or open.
data Status
  = Connecting
  | Blocked Denied
  | Open
  deriving stock Eq

frontend :: Frontend (R FrontendRoute)
frontend = Frontend
  { _frontend_head = do
      el "title" $ text "Reflex Retro"
      Theme.headScript
      elAttr "link" ("href" =: static @"main.css" <> "type" =: "text/css" <> "rel" =: "stylesheet") blank

  , _frontend_body = do
     Theme.themeButton
     subRoute_ $ \case
        FrontendRouteRoot -> do
          el "h2" $ text "Welcome!"
          el "p" $ text "Open a board at /board/{boardName}. If you're allowed to create boards, opening one that doesn't exist yet creates it, with you as its owner."

        FrontendRouteBoard -> do
          boardName <- sample . current =<< askRoute

          _ <- prerender (text "Loading...") $ mdo

            serverMsgs <- connectWebSocket boardName outbound

            let wsEvents = fmapMaybe (\case BoardEvent ev -> Just ev; _ -> Nothing) serverMsgs
                accessEvents = fmapMaybe (\case AccessInfo you a -> Just (you, a); _ -> Nothing) serverMsgs
                deniedEvents = fmapMaybe (\case AccessDenied d -> Just d; _ -> Nothing) serverMsgs

            modelDyn <- foldDyn Main.applyEvents
                                Main.initModel
                                frontendEvents

            -- Shown only after the first AccessInfo, so the default is never seen.
            accessDyn <- holdDyn ("", Access mempty mempty False) accessEvents
            status <- holdUniqDyn =<< holdDyn Connecting
              (leftmost [Blocked <$> deniedEvents, Open <$ accessEvents])

            views <- widgetHold (text "Connecting..." >> pure (never, never)) . ffor (updated status) $ \case
              Connecting -> text "Connecting..." >> pure (never, never)
              Blocked denied -> Access.deniedView boardName denied >> pure (never, never)
              Open -> do
                accessChanges <- Access.widget accessDyn
                boardEvents <- Main.widget modelDyn
                pure (boardEvents, accessChanges)

            let mainEvents = switchDyn (fst <$> views)
                frontendEvents = mergeList [mainEvents, wsEvents]
                outbound = mergeWith (<>)
                  [ pure . ClientBoardEvent <$> mainEvents
                  , pure <$> switchDyn (snd <$> views)
                  ]

            pure ()

          pure ()
  }
