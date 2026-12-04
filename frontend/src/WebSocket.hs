{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE FlexibleContexts #-}
module WebSocket
  ( connectWebSocket
  ) where

import qualified Data.Aeson as Aeson
import qualified Data.Text as T

import qualified GHCJS.DOM as DOM
import qualified GHCJS.DOM.Location as Location
import qualified GHCJS.DOM.Window as Window
import qualified Language.Javascript.JSaddle.Types as JS
import           Obelisk.Route
import           Reflex.Dom.Core

import           Common.Route
import qualified Widget.Main as Main

-- | Connect to the board's websocket on the host that served the page, so the
-- same build works on any hostname, port or reverse proxy.
connectWebSocket :: (JS.MonadJSM m, JS.MonadJSM (Performable m), PerformEvent t m, TriggerEvent t m, PostBuild t m)
                 => T.Text -> Event t Main.Ev -> m (Event t Main.Ev)
connectWebSocket boardName outboundEvents = do
  location <- Window.getLocation =<< DOM.currentWindowUnchecked
  protocol <- Location.getProtocol location
  host <- Location.getHost location

  let wsScheme :: T.Text
      wsScheme = if protocol == ("https:" :: T.Text) then "wss://" else "ws://"
      wsPath = renderBackendRoute checkedFullRouteEncoder
             $ BackendRouteWebSocket :/ boardName

  ws <- webSocket (wsScheme <> host <> wsPath)
                  def { _webSocketConfig_send =
                          pure . Aeson.encode <$> outboundEvents
                      }

  let inboundEvents = fmapMaybe Aeson.decodeStrict
                    $ _webSocket_recv ws

  pure inboundEvents
