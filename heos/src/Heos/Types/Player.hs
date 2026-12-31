-- |
-- Module      : Heos.Types.Player
-- Description : Players, play state, tracks and the queue
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The player side of the protocol (specification, sections 4.2 and 4.3):
-- the player itself, how it plays, and what it plays.
module Heos.Types.Player (
  -- * Players
  Player (..),
  PlayerId (..),
  GroupId (..),
  Network (..),

  -- * Playback
  PlayState (..),
  RepeatMode (..),
  Track (..),

  -- * Queue
  QueueId (..),
  QueueItem (..),
) where

import Data.Aeson (FromJSON (parseJSON), withObject, withText, (.!=), (.:), (.:?))
import Data.Text (Text)
import Heos.ToParam (ToParam (..))
import Heos.Types.Browse (MediaId, SourceId)
import Heos.Url (decodeValue)

-- | The id of a player, as the device gives it.
newtype PlayerId = PlayerId Int
  deriving (Show, Eq)
  deriving newtype (FromJSON)

instance ToParam PlayerId where
  toParam (PlayerId p) = toParam p

-- | The id of a group of players.
newtype GroupId = GroupId Int deriving (Show, Eq)

instance ToParam GroupId where
  toParam (GroupId g) = toParam g

-- | How a player is connected to the network.
data Network
  = WiFi
  | Wired
  | -- | The device says @unknown@, or something this library has not heard of.
    UnknownNetwork
  deriving (Show, Eq)

instance FromJSON Network where
  parseJSON = withText "network" $ \case
    "wifi" -> pure WiFi
    "wired" -> pure Wired
    _ -> pure UnknownNetwork

-- | A player: one device, or one zone of a device, that plays music.
data Player = Player
  { name :: Text
  -- ^ The name the user gave it, such as @Living Room@.
  , pid :: PlayerId
  , model :: Text
  , version :: Text
  -- ^ The firmware version.
  , ip :: Maybe Text
  -- ^ 'Nothing' when the device does not say.
  , network :: Network
  , lineout :: Maybe Int
  -- ^ The line-out level type, as the device reports it.
  , serial :: Maybe Text
  -- ^ 'Nothing' when the device has no valid serial number.
  }
  deriving (Eq, Show)

instance FromJSON Player where
  parseJSON = withObject "Player" $ \obj -> do
    name <- decodeValue <$> obj .: "name"
    pid <- obj .: "pid"
    model <- decodeValue <$> obj .: "model"
    version <- obj .: "version"
    ip <- obj .:? "ip"
    network <- obj .:? "network" .!= UnknownNetwork
    lineout <- obj .:? "lineout"
    serial <- obj .:? "serial"
    pure Player{name, pid, model, version, ip, network, lineout, serial}

-- | What a player is doing.
data PlayState = Play | Pause | Stop deriving (Show, Eq, Enum, Bounded)

instance ToParam PlayState where
  toParam = \case
    Play -> "play"
    Pause -> "pause"
    Stop -> "stop"

-- | Whether the queue repeats: all of it, one track, or not at all.
data RepeatMode = RepeatAll | RepeatOne | RepeatOff deriving (Show, Eq, Enum, Bounded)

instance ToParam RepeatMode where
  toParam = \case
    RepeatAll -> "on_all"
    RepeatOne -> "on_one"
    RepeatOff -> "off"

-- | The place of a track in the queue, counted from 1. The device
--   renumbers the queue when tracks are removed or moved.
newtype QueueId = QueueId Int
  deriving (Show, Eq)
  deriving newtype (FromJSON)

instance ToParam QueueId where
  toParam (QueueId qid) = toParam qid

-- | The track a player is playing.
data Track = Track
  { trackType :: Text
  -- ^ The kind of media, such as @song@ or @station@.
  , song :: Text
  , station :: Maybe Text
  -- ^ The station name, when a station is playing.
  , album :: Text
  , artist :: Text
  , imageUrl :: Text
  , albumId :: Maybe Text
  -- ^ 'Nothing' when the device names no album, as with some stations.
  , mid :: MediaId
  , qid :: QueueId
  -- ^ Where the track stands in the queue.
  , sid :: SourceId
  -- ^ The music source it comes from.
  }
  deriving (Show, Eq)

instance FromJSON Track where
  parseJSON = withObject "Track" $ \obj -> do
    trackType <- obj .: "type"
    song <- decodeValue <$> obj .: "song"
    station <- fmap decodeValue <$> obj .:? "station"
    album <- decodeValue <$> obj .: "album"
    artist <- decodeValue <$> obj .: "artist"
    imageUrl <- obj .: "image_url"
    albumId <- obj .:? "album_id"
    mid <- obj .: "mid"
    qid <- obj .: "qid"
    sid <- obj .: "sid"
    pure $ Track{trackType, song, station, album, artist, imageUrl, albumId, mid, sid, qid}

-- | One track of the queue.
data QueueItem = QueueItem
  { song :: Text
  , album :: Text
  , artist :: Text
  , imageUrl :: Text
  , qid :: QueueId
  -- ^ Where the track stands in the queue.
  , mid :: MediaId
  , albumId :: Text
  }
  deriving (Show, Eq)

instance FromJSON QueueItem where
  parseJSON = withObject "QueueItem" $ \obj -> do
    song <- decodeValue <$> obj .: "song"
    album <- decodeValue <$> obj .: "album"
    artist <- decodeValue <$> obj .: "artist"
    imageUrl <- obj .: "image_url"
    qid <- obj .: "qid"
    mid <- obj .: "mid"
    albumId <- obj .: "album_id"
    pure $ QueueItem{song, album, artist, imageUrl, qid, mid, albumId}
