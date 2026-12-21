-- |
-- Module      : Heos.Device
-- Description : Connecting to a device
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- Everything about a device in one import: how to connect
-- ("Heos.Device.Device"), with what settings ("Heos.Device.Parameters"),
-- and what is known about it once connected ("Heos.Device.Types",
-- "Heos.Device.State").
module Heos.Device (
  module Heos.Device.Device,
  module Heos.Device.State,
  module Heos.Device.Parameters,
  module Heos.Device.Types,
) where

import Heos.Device.Device
import Heos.Device.Parameters
import Heos.Device.State
import Heos.Device.Types
