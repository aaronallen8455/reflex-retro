{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo #-}
-- | Who is signed in, and the board's sharing: a panel where its owner adds
-- or removes people, or opens it to the whole organization.
module Widget.Access
  ( widget
  , deniedView
  ) where

import           Control.Monad.Fix (MonadFix)
import qualified Data.Set as S
import qualified Data.Text as T

import           Reflex.Dom.Core

import           Protocol
import           Widget.SimpleButton (buttonClass)
import           Widget.TextEntry (textEntry)

-- | The signed-in user and the board's access, and the owner's changes to it.
widget :: (DomBuilder t m, PostBuild t m, MonadHold t m, MonadFix m)
       => Dynamic t (T.Text, Access) -> m (Event t ClientMsg)
widget youAndAccess = divClass "access-bar" $ do
  let access = snd <$> youAndAccess
  isOwner <- holdUniqDyn $ (\(you, a) -> you == accessOwner a) <$> youAndAccess

  elClass "span" "signed-in" $ do
    text "Signed in as "
    dynText (fst <$> youAndAccess)
  elClass "span" "owner" . dyn_ . ffor isOwner $ \owner ->
    if owner
      then text "You own this board"
      else text "Owner: " >> dynText (accessOwner <$> access)

  shareClick <- buttonClass "fancy-button share-button" "Sharing"
  shown <- toggle False shareClick

  changes <- dyn . ffor ((,) <$> shown <*> isOwner) $ \case
    (False, _) -> pure never
    (True, True) -> ownerPanel access
    (True, False) -> memberPanel access >> pure never
  switchHold never changes

ownerPanel :: (DomBuilder t m, PostBuild t m, MonadHold t m, MonadFix m)
           => Dynamic t Access -> m (Event t ClientMsg)
ownerPanel access = divClass "share-panel" $ do
  orgWide <- sample (current (accessOrgWide <$> access))
  orgWideBox <- el "label" $ do
    box <- inputElement $ def
      & inputElementConfig_initialChecked .~ orgWide
      & inputElementConfig_setChecked .~ updated (accessOrgWide <$> access)
      & inputElementConfig_elementConfig . elementConfig_initialAttributes .~ ("type" =: "checkbox")
    text " Anyone in the organization can open this board"
    pure box
  let setOrgWide = attachWith (\a on -> SetAccess (accessMembers a) on)
                              (current access) (_inputElement_checkedChange orgWideBox)

  el "p" $ text "Shared with:"
  removals <- el "ul" . simpleList (S.toList . accessMembers <$> access) $ \member ->
    el "li" $ do
      dynText member
      click <- buttonClass "fancy-button remove-member" "Remove"
      pure (tag (current member) click)
  let remove = attachWith (\a m -> SetAccess (S.delete m (accessMembers a)) (accessOrgWide a))
                          (current access) (switchDyn (leftmost <$> removals))

  entered <- textEntry "Add someone by email, then press Enter"
  let added = fmapMaybe (either (const Nothing) normalizeEmail) entered
      add = attachWith (\a m -> SetAccess (S.insert m (accessMembers a)) (accessOrgWide a))
                       (current access) added

  pure (leftmost [setOrgWide, remove, add])

memberPanel :: (DomBuilder t m, PostBuild t m)
            => Dynamic t Access -> m ()
memberPanel access = divClass "share-panel" $ do
  el "p" . dynText . ffor access $ \a ->
    if accessOrgWide a
      then "Anyone in the organization can open this board."
      else "Shared with: " <> T.intercalate ", " (S.toList (accessMembers a))
  el "p" $ text "Only the owner can change who has access."

-- | Why the board can't be opened.
deniedView :: DomBuilder t m => T.Text -> Denied -> m ()
deniedView boardName denied = divClass "access-denied" $ do
  el "h2" $ text "Can't open this board"
  el "p" . text $ case denied of
    NotSignedIn ->
      "You aren't signed in."
    NoAccess owner ->
      "You don't have access to the board \"" <> boardName <> "\". Ask its owner, "
        <> owner <> ", to share it with you."
    NoSuchBoard ->
      "There's no board named \"" <> boardName <> "\", and you can't create boards. "
        <> "Ask someone who can to create it and share it with you."
