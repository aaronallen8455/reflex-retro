{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Messages between the frontend and the backend over a board's websocket,
-- and who may open a board.
module Protocol
  ( Access (..)
  , canOpen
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

-- | Who may open a board. Everyone who can open it can edit it; only the
-- owner can change who has access.
data Access = Access
  { accessOwner   :: T.Text
  , accessMembers :: S.Set T.Text
    -- | Anyone who can sign in (everyone in the organization).
  , accessOrgWide :: Bool
  } deriving stock (Show, Eq)

canOpen :: T.Text -> Access -> Bool
canOpen user access =
  user == accessOwner access
    || user `S.member` accessMembers access
    || accessOrgWide access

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
    -- | The board's owner, to ask for access.
  | NoAccess T.Text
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
    -- | Owner only: the new members, and whether the board is open to the
    -- whole organization.
  | SetAccess (S.Set T.Text) Bool

Aeson.deriveJSON Aeson.defaultOptions ''Access
Aeson.deriveJSON Aeson.defaultOptions ''Denied
Aeson.deriveJSON Aeson.defaultOptions ''ServerMsg
Aeson.deriveJSON Aeson.defaultOptions ''ClientMsg
