-- |
-- Module      : Heos.Types.System
-- Description : The account and the on/off switch
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The system side of the protocol (specification, section 4.1): the HEOS
-- account, and the on/off switch that events, mute and power all share.
module Heos.Types.System (
  Account (..),
  Credentials (..),
  OnOff (..),
  UpdateState,
  parseUpdateState,
) where

import Data.Aeson (FromJSON)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Heos.ToParam (ToParam (..))

-- | The login and password of a HEOS account. 'show' hides the
--   password.
data Credentials = Credentials {login :: Text, password :: Text} deriving (Eq, Generic)

instance FromJSON Credentials

instance Show Credentials where
  show (Credentials login _) = "Login=" <> T.unpack login <> " Password=<hidden>"

-- | The user name of the HEOS account the device is signed in to.
newtype Account = Account Text deriving (Show, Eq)

-- | A switch with two positions.
data OnOff = On | Off deriving (Show, Eq, Ord, Enum, Bounded)

instance ToParam OnOff where
  toParam status = case status of
    On -> "on"
    Off -> "off"

-- | Whether a firmware update is waiting for the device.
data UpdateState = UpdateNone | UpdateExist deriving (Show, Eq)

-- | Read @"update_none"@ or @"update_exist"@.
parseUpdateState :: Text -> Maybe UpdateState
parseUpdateState = \case
  "update_none" -> Just UpdateNone
  "update_exist" -> Just UpdateExist
  _ -> Nothing
