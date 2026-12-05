{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RecursiveDo #-}
module WebSocket
  ( connectWebSocket
  ) where

import           Control.Monad.Fix (MonadFix)
import qualified Data.Aeson as Aeson
import qualified Data.Text as T

import qualified GHCJS.DOM as DOM
import qualified GHCJS.DOM.Location as Location
import qualified GHCJS.DOM.Window as Window
import qualified Language.Javascript.JSaddle.Types as JS
import           Obelisk.Route
import           Reflex.Dom.Core

import           Common.Route
import           Protocol (ClientMsg, ServerMsg (..))

-- | Connect to the board's websocket on the host that served the page, so the
-- same build works on any hostname, port or reverse proxy.
--
-- Reconnects a second after the connection closes, unless the server denied
-- access. (reflex-dom's own reconnecting can't be stopped.)
connectWebSocket :: (JS.MonadJSM m, JS.MonadJSM (Performable m), PerformEvent t m, TriggerEvent t m, PostBuild t m, MonadHold t m, MonadFix m, Adjustable t m)
                 => T.Text -> Event t [ClientMsg] -> m (Event t ServerMsg)
connectWebSocket boardName outbound = mdo
  location <- Window.getLocation =<< DOM.currentWindowUnchecked
  protocol <- Location.getProtocol location
  host <- Location.getHost location

  let wsScheme :: T.Text
      wsScheme = if protocol == ("https:" :: T.Text) then "wss://" else "ws://"
      wsPath = renderBackendRoute checkedFullRouteEncoder
             $ BackendRouteWebSocket :/ boardName

      connect = do
        ws <- webSocket (wsScheme <> host <> wsPath)
                        def { _webSocketConfig_send = map Aeson.encode <$> outbound
                            , _webSocketConfig_reconnect = False
                            }
        pure ( fmapMaybe Aeson.decodeStrict (_webSocket_recv ws)
             , () <$ _webSocket_close ws )

  connection <- widgetHold connect (connect <$ reconnect)
  let received = switchDyn (fst <$> connection)
      closed = switchDyn (snd <$> connection)

  denied <- hold False (True <$ ffilter isDenied received)
  reconnect <- delay 1 (gate (not <$> denied) closed)

  pure received
  where
    isDenied (AccessDenied _) = True
    isDenied _ = False
