-- |
-- Module      : Heos.Device
-- Description : Connecting to a device
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- How to connect to a device, and with what settings. The actions to run
-- on it are in "Heos.Operations".
module Heos.Device (
  -- * Connecting
  withSupervised,

  -- * Settings
  DeviceParams (..),
  defaultParams,
  HeosParams (..),
  AvrParams (..),

  -- * A connected device
  DeviceEnv,
  DeviceM,
  onHeos,
) where

import Heos.Device.Parameters
import Heos.Device.Supervisor
import Heos.Device.Types
