-- |
-- Module      : Heos.Error
-- Description : Everything the library throws
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The exceptions of the library, one type per layer. Each has a
-- 'displayException' fit to show to a person.
module Heos.Error (
  AvrError (..),
  ConnectionError (..),
  CommandError (..),
  DiscoveryError (..),
) where

import Control.Exception (Exception (..), IOException, SomeException)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as T
import Network.Socket (SockAddr)

-- | Why no HEOS device was found on the network.
data DiscoveryError
  = -- | The search could not be sent: no network, or no route to the
    --   multicast group.
    SocketFailure IOException
  | -- | Nothing answered the search in time.
    NoResponse
  | -- | Something answered, but none of it is a HEOS device. Carries the
    --   addresses that did answer.
    NoHeosDevice (NonEmpty SockAddr)
  deriving (Show, Eq)

instance Exception DiscoveryError where
  displayException (SocketFailure e) = "Socket failure: " <> show e
  displayException NoResponse = "No response"
  displayException (NoHeosDevice addr) = "Found non-Heos device: " <> show addr

-- | Why the link to the device is not usable.
data ConnectionError
  = -- | The device closed the connection, or it could not be opened.
    ConnectionLost
  | -- | The device sent a line longer than
    --   'Heos.Device.maxLineLength'.
    LineTooLong
  | -- | The device reports no players.
    NoPlayers
  | -- | No player has the name asked for. Carries that name and the names of the players there are.
    PlayerNotFound Text [Text]
  | -- | A background thread of the connection died with this exception.
    BackgroundFailure SomeException
  | -- | There is no connection right now; the library is reconnecting.
    Unavailable
  deriving (Show)

instance Exception ConnectionError where
  displayException ConnectionLost = "Heos device closed the connection"
  displayException LineTooLong = "Heos device sent a line longer than allowed"
  displayException NoPlayers = "No Heos players in the local network"
  displayException (PlayerNotFound name rest) = "No player named " <> T.unpack name <> ". Players here: " <> (T.unpack . T.intercalate ", " $ rest)
  displayException (BackgroundFailure e) = "A background thread died: " <> displayException e
  displayException Unavailable = "HEOS device is not available, reconnecting"

-- | Why a single command failed. The connection itself is still fine.
data CommandError
  = -- | The device refused the command. Carries the error id and the text
    --   of its reply, when present.
    Refused (Maybe Int) (Maybe Text)
  | -- | The reply could not be understood.
    Unreadable Text
  | -- | No reply came within 'Heos.Device.commandTimeout'.
    NoReply
  | -- | Nobody is signed in to the music service, or the sign-in is no
    --   longer good. People sign in to a service in the HEOS app.
    NotSignedIn
  | -- | The source cannot be searched for this kind of item. Nothing was
    --   searched.
    NotSearchable
  | -- | The service has no tracks of this artist to play.
    NoTracks
  deriving (Show, Eq)

instance Exception CommandError where
  displayException (Refused eid text) = "Heos device refused: " <> maybe "" T.unpack text <> maybe "" ((" eid=" <>) . show) eid
  displayException (Unreadable msg) = "Heos device sent an unreadable reply: " <> T.unpack msg
  displayException NoReply = "Heos device did not answer in time"
  displayException NotSignedIn = "Nobody is signed in to this music service"
  displayException NotSearchable = "This source cannot be searched for this"
  displayException NoTracks = "There are no tracks of this artist"

-- | Why a command on the receiver's own control line (telnet) failed.
data AvrError
  = -- | No answer came within 'Heos.Device.requestTimeout'.
    AvrNoReply
  | -- | The control line is not open. Nothing was sent.
    AvrUnavailable
  | -- | There is no control line: 'Heos.Device.DeviceParams' leaves it out,
    --   or the device does not say the address of the chosen player.
    AvrDisabled
  | -- | The control line dropped after the command went out and before the
    --   answer came. The receiver may have carried it out.
    AvrLineDropped
  deriving (Show, Eq)

instance Exception AvrError where
  displayException AvrNoReply = "Heos device did not answer via AVR in time"
  displayException AvrUnavailable = "Heos device is not reachable over AVR"
  displayException AvrDisabled = "There is no AVR line: it is switched off in the parameters, or the address of the player is not known"
  displayException AvrLineDropped = "The AVR line dropped before the Heos device answered"
