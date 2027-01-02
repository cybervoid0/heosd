-- |
-- Module      : Heos.Internal
-- Description : The insides of the library, with no promises
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : unstable
--
-- Everything under the hood: sockets, framing, the text of commands and
-- replies, the tracking of the device's state. An application needs none
-- of it: start with "Heos".
--
-- It is here for tests and for experiments. Anything in this module may
-- change or disappear in any version, a minor one included.
module Heos.Internal (
  module Heos.Address,
  module Heos.Command.Avr,
  module Heos.Command.Heos,
  module Heos.Connection.Avr,
  module Heos.Connection.Avr.Types,
  module Heos.Connection.Framing,
  module Heos.Connection.Heos,
  module Heos.Connection.Heos.Types,
  module Heos.Device.Parameters,
  module Heos.Device.State,
  module Heos.Device.Supervisor,
  module Heos.Device.Types,
  module Heos.Discovery,
  module Heos.Envelope.Avr,
  module Heos.Envelope.Heos,
  module Heos.Json,
  module Heos.Lock,
  module Heos.Socket,
  module Heos.ToParam,
  module Heos.Url,
) where

import Heos.Address
import Heos.Command.Avr
import Heos.Command.Heos
import Heos.Connection.Avr
import Heos.Connection.Avr.Types
import Heos.Connection.Framing
import Heos.Connection.Heos
import Heos.Connection.Heos.Types
import Heos.Device.Parameters
import Heos.Device.State
import Heos.Device.Supervisor
import Heos.Device.Types
import Heos.Discovery
import Heos.Envelope.Avr
import Heos.Envelope.Heos
import Heos.Json
import Heos.Lock
import Heos.Socket
import Heos.ToParam
import Heos.Url
