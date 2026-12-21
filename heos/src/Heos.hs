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
-- >     runApp device $ do
-- >       setVolume 15
-- >       whereToSearch AlbumKind >>= \case
-- >         Nothing -> pure ()
-- >         Just (source, criterion) ->
-- >           search source criterion "Kind of Blue" >>= \case
-- >             [] -> pure ()
-- >             found : _ -> playItem found.target
--
-- Failures are thrown as the exceptions of "Heos.Error".
--
-- For a command "Heos.Operations" does not cover, build a 'Command' and
-- send it with 'sendCommand'.
module Heos (
  -- * Connecting
  module Heos.Device,
  module Heos.App,

  -- * Operations
  module Heos.Operations,

  -- * Any other command
  sendCommand,
  getPlayerId,

  -- * Types of the protocol
  module Heos.Types,
  module Heos.Time,

  -- * Errors
  module Heos.Error,

  -- * Logging
  module Heos.Logger,

  -- * Commands and replies
  module Heos.Command.Heos,
  module Heos.Command.Avr,
  module Heos.Envelope.Heos,
  module Heos.Envelope.Avr,
  module Heos.ToParam,
  lookupParam,
) where

import Heos.App
import Heos.Command.Avr
import Heos.Command.Heos
import Heos.Connection.Heos (getPlayerId, sendCommand)
import Heos.Device
import Heos.Envelope.Avr
import Heos.Envelope.Heos
import Heos.Error
import Heos.Logger
import Heos.Operations
import Heos.Time
import Heos.ToParam
import Heos.Types
import Heos.Url (lookupParam)
