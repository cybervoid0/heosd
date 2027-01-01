-- |
-- Module      : Heos.Address
-- Description : Network addresses as text
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The device writes addresses as text, a socket takes them as numbers.
module Heos.Address (parseAddress, showAddress) where

import Data.IP (IPv4, fromHostAddress, toHostAddress)
import Data.Text (Text)
import Data.Text qualified as T
import Network.Socket (HostAddress)
import Text.Read (readMaybe)

-- | An address out of its text. @"192.168.1.20"@ gives the address a
--   socket can connect to; @"kitchen"@ and @"300.1.1.1"@ give 'Nothing'.
parseAddress :: Text -> Maybe HostAddress
parseAddress = fmap toHostAddress . readMaybe @IPv4 . T.unpack

-- | The text of an address, such as @"192.168.1.20"@.
showAddress :: HostAddress -> Text
showAddress = T.pack . show . fromHostAddress
