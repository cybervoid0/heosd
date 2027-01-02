-- |
-- Module      : Heos
-- Description : Control Denon and Marantz devices over the HEOS CLI protocol
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The whole library in one import.
--
-- Everything a device can be asked to do is in "Heos.Operations".
--
-- 'withSupervised' finds the device on the local network, connects and
-- keeps the connection alive; the actions of "Heos.Operations" then
-- run on it with 'runApp'.
--
-- > {-# LANGUAGE LambdaCase, OverloadedRecordDot, OverloadedStrings #-}
-- > import Heos
-- > import System.IO (stderr)
-- >
-- > main :: IO ()
-- > main = do
-- >   logger <- newLogger stderr Warn
-- >   withSupervised (defaultParams logger) $ \getDevice -> do
-- >     device <- getDevice
-- >     started <- runApp device $ do
-- >       setVolume 15
-- >       findService "Tidal" >>= \case
-- >         Left _ -> pure False
-- >         Right tidal ->
-- >           search tidal.sid AlbumKind "Kind of Blue" >>= \case
-- >             [] -> pure False
-- >             album : _ -> playAll [album.target]
-- >     putStrLn $ if started then "Playing" else "Nothing plays"
--
-- Failures are thrown as the exceptions of "Heos.Error".
--
-- For a command "Heos.Operations" does not cover, build a 'Command' and
-- send it with 'sendCommand'.
module Heos (
  -- * Operations
  module Heos.Operations,

  -- * Connecting
  module Heos.Device,
  module Heos.App,

  -- * Types of the protocol
  module Heos.Types,
  module Heos.Time,

  -- * Errors
  module Heos.Error,

  -- * Logging
  module Heos.Logger,

  -- * Any other command
  sendCommand,
  getPlayerId,
  Command (..),
  ServiceOption (..),
  Range (..),
  Page (..),
  QuickSelectId (..),
  InputName (..),

  -- ** Replies that come as the device sent them
  Envelope (..),
  HeosHeader (..),
  HeosResult (..),
  decodePayload,
  fromMessage,
) where

import Heos.App
import Heos.Command.Heos
import Heos.Connection.Heos (getPlayerId, sendCommand)
import Heos.Device
import Heos.Envelope.Heos
import Heos.Error
import Heos.Logger
import Heos.Operations
import Heos.Time
import Heos.Types
