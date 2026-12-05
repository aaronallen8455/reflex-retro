{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo #-}
-- | The color theme: the OS setting, unless the visitor picks light or dark
-- with the theme button. The choice is remembered in the browser's
-- localStorage.
--
-- 'headScript' applies a saved choice before the page is drawn, so it never
-- flashes the wrong theme; the stylesheet does the rest from the
-- @data-theme@ attribute on @<html>@.
module Widget.Theme
  ( headScript
  , themeButton
  ) where

import           Control.Monad (void)
import           Data.Map (Map)
import qualified Data.Text as T
import           Language.Javascript.JSaddle (fromJSValUnchecked, jsg, liftJSM, ( # ))

import           Reflex.Dom.Core

data Theme = System | Light | Dark
  deriving stock (Eq, Show)

-- | Defines @window.retroTheme@, which the toggle uses, and applies the
-- saved theme. A <script> in the head runs before the body is drawn.
headScript :: DomBuilder t m => m ()
headScript = el "script" $ text
  "(function () {\n\
  \  var key = 'retro-theme';\n\
  \  function apply(theme) {\n\
  \    if (theme === 'light' || theme === 'dark') {\n\
  \      document.documentElement.setAttribute('data-theme', theme);\n\
  \    } else {\n\
  \      document.documentElement.removeAttribute('data-theme');\n\
  \    }\n\
  \  }\n\
  \  window.retroTheme = {\n\
  \    get: function () {\n\
  \      try { return localStorage.getItem(key) || 'system'; } catch (e) { return 'system'; }\n\
  \    },\n\
  \    set: function (theme) {\n\
  \      apply(theme);\n\
  \      try {\n\
  \        if (theme === 'system') { localStorage.removeItem(key); } else { localStorage.setItem(key, theme); }\n\
  \      } catch (e) {}\n\
  \    }\n\
  \  };\n\
  \  apply(window.retroTheme.get());\n\
  \})();\n"

-- | A button that cycles System, Light and Dark.
themeButton :: (DomBuilder t m, Prerender t m) => m ()
themeButton = prerender_ (void $ staticButton System) $ mdo
  saved <- liftJSM $ fromJSValUnchecked =<< (jsg ("retroTheme" :: T.Text) # ("get" :: T.Text) $ ())
  theme <- foldDyn (const next) (parse saved) click
  click <- dynButton theme
  performEvent_ . ffor (updated theme) $ \t ->
    liftJSM . void $ jsg ("retroTheme" :: T.Text) # ("set" :: T.Text) $ [render t]
  where
    dynButton theme = do
      (e, _) <- elDynAttr' "button" (attrs <$> theme) (dynText (label <$> theme))
      pure (domEvent Click e)
    staticButton t = do
      (e, _) <- elAttr' "button" (attrs t) (text (label t))
      pure (domEvent Click e)

attrs :: Theme -> Map T.Text T.Text
attrs t =
  "class" =: "fancy-button theme-button"
    <> "title" =: ("Color theme: " <> describe t <> ". Click to change.")

label :: Theme -> T.Text
label t = "Theme: " <> T.pack (show t)

describe :: Theme -> T.Text
describe = \case
  System -> "following your system setting"
  Light -> "light"
  Dark -> "dark"

next :: Theme -> Theme
next = \case
  System -> Light
  Light -> Dark
  Dark -> System

render :: Theme -> T.Text
render = \case
  System -> "system"
  Light -> "light"
  Dark -> "dark"

parse :: T.Text -> Theme
parse = \case
  "light" -> Light
  "dark" -> Dark
  _ -> System
