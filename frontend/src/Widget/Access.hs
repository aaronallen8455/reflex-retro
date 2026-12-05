{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo #-}
-- | Who is signed in, and the board's sharing: a panel where its owners add
-- or remove people and owners, or open it to the whole organization.
module Widget.Access
  ( widget
  , deniedView
  ) where

import           Control.Monad.Fix (MonadFix)
import qualified Data.Set as S
import qualified Data.Text as T

import           Reflex.Dom.Core

import           Protocol
import           Widget.SimpleButton (buttonClass, buttonDynAttr)
import           Widget.TextEntry (textEntry)

-- | The signed-in user and the board's access, and an owner's changes to it.
widget :: (DomBuilder t m, PostBuild t m, MonadHold t m, MonadFix m)
       => Dynamic t (T.Text, Access) -> m (Event t ClientMsg)
widget youAndAccess = divClass "access-bar" $ do
  let access = snd <$> youAndAccess
  owner <- holdUniqDyn $ uncurry isOwner <$> youAndAccess

  elClass "span" "signed-in" $ do
    text "Signed in as "
    dynText (fst <$> youAndAccess)
  elClass "span" "owner" . dynText . ffor youAndAccess $ \(you, a) ->
    let others = S.toList (S.delete you (accessOwners a))
     in if isOwner you a
          then "You own this board" <> (if null others then "" else ", with " <> commas others)
          else ownersText (accessOwners a)

  shareClick <- buttonClass "fancy-button share-button" "Sharing"
  shown <- toggle False shareClick

  changes <- dyn . ffor ((,) <$> shown <*> owner) $ \case
    (False, _) -> pure never
    (True, True) -> ownerPanel youAndAccess
    (True, False) -> memberPanel access >> pure never
  switchHold never changes

ownerPanel :: forall t m. (DomBuilder t m, PostBuild t m, MonadHold t m, MonadFix m)
           => Dynamic t (T.Text, Access) -> m (Event t ClientMsg)
ownerPanel youAndAccess = divClass "share-panel" $ do
  let access = snd <$> youAndAccess
      change :: (x -> Access -> Access) -> Event t x -> Event t ClientMsg
      change = changeAccess access

  orgWide <- sample (current (accessOrgWide <$> access))
  orgWideBox <- el "label" $ do
    box <- inputElement $ def
      & inputElementConfig_initialChecked .~ orgWide
      & inputElementConfig_setChecked .~ updated (accessOrgWide <$> access)
      & inputElementConfig_elementConfig . elementConfig_initialAttributes .~ ("type" =: "checkbox")
    text " Anyone in the organization can open this board"
    pure box
  let setOrgWide = change (\on a -> a { accessOrgWide = on }) (_inputElement_checkedChange orgWideBox)

  -- Owners. Removing an owner keeps them as a member; the last owner can't
  -- be removed.
  el "p" $ text "Owners:"
  let soleOwner = (== 1) . S.size . accessOwners <$> access
  demotions <- el "ul" . simpleList (S.toList . accessOwners <$> access) $ \o ->
    el "li" $ do
      el "span" . dynText $ (\you x -> if x == you then x <> " (you)" else x) <$> (fst <$> youAndAccess) <*> o
      click <- buttonDynAttr
        (ffor soleOwner $ \sole -> "class" =: "fancy-button remove-owner"
                                   <> (if sole then "style" =: "display: none" else mempty))
        "Remove as owner"
      pure (tag (current o) click)
  let demote = change (\o a -> a { accessOwners = S.delete o (accessOwners a)
                                 , accessMembers = S.insert o (accessMembers a) })
                      (switchDyn (leftmost <$> demotions))

  -- Members.
  el "p" $ text "Shared with:"
  memberActions <- el "ul" . simpleList (S.toList . accessMembers <$> access) $ \m ->
    el "li" $ do
      el "span" $ dynText m
      promote <- buttonClass "fancy-button make-owner" "Make owner"
      remove <- buttonClass "fancy-button remove-member" "Remove"
      pure $ leftmost [ (,) True <$> tag (current m) promote
                      , (,) False <$> tag (current m) remove ]
  let memberChange = change (\(promote, m) a ->
        a { accessMembers = S.delete m (accessMembers a)
          , accessOwners = if promote then S.insert m (accessOwners a) else accessOwners a })
        (switchDyn (leftmost <$> memberActions))

  entered <- textEntry "Add someone by email, then press Enter"
  let added = fmapMaybe (either (const Nothing) normalizeEmail) entered
      add = change (\m a -> if isOwner m a then a else a { accessMembers = S.insert m (accessMembers a) })
                   added

  pure (leftmost [setOrgWide, demote, memberChange, add])

memberPanel :: (DomBuilder t m, PostBuild t m)
            => Dynamic t Access -> m ()
memberPanel access = divClass "share-panel" $ do
  el "p" . dynText $ ownersText . accessOwners <$> access
  el "p" . dynText . ffor access $ \a ->
    if accessOrgWide a
      then "Anyone in the organization can open this board."
      else "Shared with: " <> commas (S.toList (accessMembers a))
  el "p" $ text "Only owners can change who has access."

-- | An access change, applied to the access at the time of the event.
changeAccess :: Reflex t => Dynamic t Access -> (x -> Access -> Access) -> Event t x -> Event t ClientMsg
changeAccess access f = attachWith (\a x -> SetAccess (f x a)) (current access)

ownersText :: S.Set T.Text -> T.Text
ownersText owners =
  (if S.size owners == 1 then "Owner: " else "Owners: ") <> commas (S.toList owners)

commas :: [T.Text] -> T.Text
commas = T.intercalate ", "

-- | Why the board can't be opened.
deniedView :: DomBuilder t m => T.Text -> Denied -> m ()
deniedView boardName denied = divClass "access-denied" $ do
  el "h2" $ text "Can't open this board"
  el "p" . text $ case denied of
    NotSignedIn ->
      "You aren't signed in."
    NoAccess owners ->
      "You don't have access to the board \"" <> boardName <> "\". Ask "
        <> (case S.toList owners of
              [o] -> "its owner, " <> o <> ","
              os -> "one of its owners (" <> commas os <> ")")
        <> " to share it with you."
    NoSuchBoard ->
      "There's no board named \"" <> boardName <> "\", and you can't create boards. "
        <> "Ask someone who can to create it and share it with you."
