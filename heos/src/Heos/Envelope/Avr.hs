-- |
-- Module      : Heos.Envelope.Avr
-- Description : Lines from the receiver's control line
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- What the receiver sends on its own control line (telnet), and how it
-- is read.
module Heos.Envelope.Avr (
  AvrResponse (..),
  decodeAvrLine,
) where

import Data.ByteString (ByteString)
import Heos.Types (OnOff (..))

-- | One line from the receiver.
data AvrResponse
  = -- | The receiver is on or in standby.
    PowerStatus OnOff
  | -- | A line the library does not read, as received.
    AvrResponseUnknown ByteString
  deriving (Show, Eq)

-- | Read one line, without its line ending.
decodeAvrLine :: ByteString -> AvrResponse
decodeAvrLine = \case
  "PWON" -> PowerStatus On
  "PWSTANDBY" -> PowerStatus Off
  other -> AvrResponseUnknown other
