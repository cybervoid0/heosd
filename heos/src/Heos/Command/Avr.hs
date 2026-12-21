-- |
-- Module      : Heos.Command.Avr
-- Description : Commands of the receiver's control line
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The commands sent on the receiver's own control line (telnet). The
-- HEOS protocol cannot switch the receiver on or off; this line can.
module Heos.Command.Avr (
  AvrCommand (..),
  renderAvrCommand,
) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Heos.Types (OnOff (..))

-- | A command and the type of its answer.
data AvrCommand a where
  -- | Ask whether the receiver is on.
  GetPower :: AvrCommand OnOff
  -- | Switch the receiver on, or to standby.
  SetPower :: OnOff -> AvrCommand ()

deriving stock instance Show (AvrCommand a)

-- | The bytes to send for a command, with the line ending.
renderAvrCommand :: AvrCommand a -> ByteString
renderAvrCommand = encodeUtf8 . (<> "\r") . go
 where
  go :: AvrCommand a -> Text
  go = \case
    GetPower -> "PW?"
    SetPower pw -> case pw of
      On -> "PWON"
      Off -> "PWSTANDBY"
