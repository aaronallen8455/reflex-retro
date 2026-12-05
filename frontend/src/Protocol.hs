{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Messages between the frontend and the backend over a board's websocket,
-- and who may open a board.
module Protocol
  ( Access (..)
  , canOpen
  , isOwner
  , normalizeEmail
  , Denied (..)
  , ServerMsg (..)
  , ClientMsg (..)
  ) where

import qualified Data.Aeson.TH as Aeson
import qualified Data.Char as Char
import qualified Data.Set as S
import qualified Data.Text as T

import           Widget.Main (Ev)

-- | Who may open a board. Everyone who can open it can edit it; only its
-- owners can change who has access, owners included. A board always has at
-- least one owner.
data Access = Access
  { accessOwners  :: S.Set T.Text
    -- | People with access who aren't owners.
  , accessMembers :: S.Set T.Text
    -- | Anyone who can sign in (everyone in the organization).
  , accessOrgWide :: Bool
  } deriving stock (Show, Eq)

canOpen :: T.Text -> Access -> Bool
canOpen user access =
  isOwner user access
    || user `S.member` accessMembers access
    || accessOrgWide access

isOwner :: T.Text -> Access -> Bool
isOwner user access = user `S.member` accessOwners access

-- | Lower-case an email address, or 'Nothing' if it doesn't look like one.
normalizeEmail :: T.Text -> Maybe T.Text
normalizeEmail raw =
  case T.splitOn "@" email of
    [local, domain]
      | not (T.null local), not (T.null domain), T.length email <= 254
      , not (T.any Char.isSpace email) -> Just email
    _ -> Nothing
  where
    email = T.toLower (T.strip raw)

-- | Why the server refused to open a board.
data Denied
  = NotSignedIn
    -- | The board's owners, to ask for access.
  | NoAccess (S.Set T.Text)
    -- | The board doesn't exist, and this user can't create boards.
  | NoSuchBoard
  deriving stock (Show, Eq)

data ServerMsg
  = BoardEvent Ev
    -- | The connected user's email, and the board's access. Sent when the
    -- connection opens, before the board, and whenever the access changes.
  | AccessInfo T.Text Access
    -- | Sent before the server closes the connection.
  | AccessDenied Denied

data ClientMsg
  = ClientBoardEvent Ev
    -- | Owners only: the board's new access. Refused if it has no owners.
  | SetAccess Access

Aeson.deriveJSON Aeson.defaultOptions ''Access
Aeson.deriveJSON Aeson.defaultOptions ''Denied
Aeson.deriveJSON Aeson.defaultOptions ''ServerMsg
Aeson.deriveJSON Aeson.defaultOptions ''ClientMsg
