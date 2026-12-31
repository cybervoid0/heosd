-- |
-- Module      : Heos.Types.Browse
-- Description : Music sources, search and what can be played
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The browse side of the protocol (specification, section 4.4): music
-- sources, what can be searched in them, what a search returns, and what
-- of that can be played or queued.
module Heos.Types.Browse (
  -- * Sources
  MusicSource (..),
  SourceId (..),
  ContainerId (..),
  MediaId (..),
  Playlist (..),
  Station (..),
  playlistSource,
  tuneInSource,
  stationCriteria,

  -- * Search
  SearchKind (..),
  SearchCriterion (..),
  SearchCriteriaId (..),
  SearchResult (..),
  Found (..),
  criterionFor,
  toFound,
  toStation,

  -- * Playing
  Playable (..),
  QueueMode (..),
) where

import Control.Monad (guard)
import Data.Aeson (FromJSON (parseJSON), withObject, (.:), (.:?))
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Heos.Json (trueFalse, yesNo)
import Heos.ToParam (ToParam (..))
import Heos.Url (decodeValue)

-- Constants ---------------------------------------------------------------

-- | The source that holds the playlists saved on the device.
playlistSource :: SourceId
playlistSource = SourceId 1025

-- | Radio (TuneIn) source ID
tuneInSource :: SourceId
tuneInSource = SourceId 3

-- | How TuneIn searches for stations: the only way it has.
stationCriteria :: SearchCriteriaId
stationCriteria = SearchCriteriaId 4

-- Types ---------------------------------------------------------------

-- | The id of a music source: a streaming service such as Tidal, a
--   local server, or an input of the device.
newtype SourceId = SourceId Int
  deriving (Show, Eq, Ord)
  deriving newtype (FromJSON)

instance ToParam SourceId where
  toParam (SourceId sid) = toParam sid

-- | The id of something that holds tracks: an album, a playlist, an
--   artist.
newtype ContainerId = ContainerId Text
  deriving (Show, Eq)
  deriving newtype (FromJSON)

instance ToParam ContainerId where
  toParam (ContainerId cid) = cid

-- | The id of a single track or station.
newtype MediaId = MediaId Text
  deriving (Show, Eq)
  deriving newtype (FromJSON)

instance ToParam MediaId where
  toParam (MediaId mid) = mid

-- | The id of one way to search a source, such as by artist. Every
--   source numbers its own.
newtype SearchCriteriaId = SearchCriteriaId Int
  deriving (Show, Eq)
  deriving newtype (FromJSON)

instance ToParam SearchCriteriaId where
  toParam (SearchCriteriaId scid) = toParam scid

-- | What to search for.
data SearchKind = ArtistKind | AlbumKind | TrackKind | PlaylistKind deriving (Show, Eq)

-- | What adding to the queue does to what is already there.
data QueueMode
  = -- | Add it and start playing it now.
    AddPlayNow
  | -- | Put it after the current track.
    AddPlayNext
  | -- | Put it at the end of the queue.
    AddToEnd
  | -- | Empty the queue, add it, and start playing.
    AddReplaceAndPlay
  deriving (Show, Eq)

instance ToParam QueueMode where
  toParam = \case
    AddPlayNow -> "1"
    AddPlayNext -> "2"
    AddToEnd -> "3"
    AddReplaceAndPlay -> "4"

-- | Something that can be put in the queue.
data Playable
  = -- | One track: its source, the container it belongs to, and its id.
    PlayTrack SourceId ContainerId MediaId
  | -- | A whole container, such as an album or a playlist.
    PlayContainer SourceId ContainerId
  deriving (Show, Eq, Generic)

instance FromJSON Playable

-- | A music source, as the device lists it.
data MusicSource = MusicSource
  { name :: Text
  , imageUrl :: Text
  , sourceType :: Text
  -- ^ The kind of source, such as @music_service@.
  , sid :: SourceId
  , available :: Bool
  -- ^ Whether the source can be used right now.
  , serviceUsername :: Maybe Text
  -- ^ The account signed in to the service, if any.
  }
  deriving (Eq, Show)

instance FromJSON MusicSource where
  parseJSON = withObject "MusicSource" $ \obj -> do
    name <- decodeValue <$> obj .: "name"
    imageUrl <- obj .: "image_url"
    sourceType <- obj .: "type"
    sid <- obj .: "sid"
    available <- obj .: "available" >>= trueFalse
    serviceUsername <- obj .:? "service_username"
    pure $ MusicSource{name, imageUrl, sourceType, sid, available, serviceUsername}

-- | One way a source can be searched.
data SearchCriterion = SearchCriterion
  { name :: Text
  -- ^ What it searches by, such as @Artist@ or @Track@.
  , scid :: SearchCriteriaId
  , wildcard :: Bool
  -- ^ Whether the query may contain wildcards.
  , cid :: Maybe ContainerId
  , playable :: Maybe Bool
  }
  deriving (Eq, Show)

instance FromJSON SearchCriterion where
  parseJSON = withObject "SearchCriterion" $ \obj -> do
    name <- obj .: "name"
    scid <- obj .: "scid"
    wildcard <- obj .: "wildcard" >>= yesNo
    cid <- obj .:? "cid"
    playable <- obj .:? "playable" >>= traverse yesNo
    pure $ SearchCriterion{name, scid, wildcard, cid, playable}

-- | The id to search by for this kind, among the criteria of one source.
criterionFor :: SearchKind -> [SearchCriterion] -> Maybe SearchCriteriaId
criterionFor kind = ((.scid) <$>) . find (\sc -> sc.name == wanted)
 where
  wanted = case kind of
    ArtistKind -> "Artist"
    AlbumKind -> "Album"
    TrackKind -> "Track"
    PlaylistKind -> "Playlist"

-- | One line of a search reply. The device sends @&@ in a name as @%26@;
--   here it is @&@ again. The ids stay as they came: a TuneIn id may hold
--   a @%26@ of its own, and has to go back unchanged.
data SearchResult = SearchResult
  { container :: Bool
  -- ^ Whether it holds other items, like an album does.
  , mid :: Maybe MediaId
  , cid :: Maybe ContainerId
  , resultType :: Text
  -- ^ The kind of item, such as @song@, @album@ or @artist@.
  , artist :: Maybe Text
  , album :: Maybe Text
  , albumId :: Maybe Text
  , playable :: Bool
  , name :: Text
  , imageUrl :: Text
  }
  deriving (Eq, Show)

instance FromJSON SearchResult where
  parseJSON = withObject "SearchResult" $ \obj -> do
    container <- obj .: "container" >>= yesNo
    mid <- obj .:? "mid"
    cid <- obj .:? "cid"
    resultType <- obj .: "type"
    artist <- fmap decodeValue <$> obj .:? "artist"
    album <- fmap decodeValue <$> obj .:? "album"
    albumId <- obj .:? "album_id"
    playable <- obj .: "playable" >>= yesNo
    name <- decodeValue <$> obj .: "name"
    imageUrl <- obj .: "image_url"
    pure $ SearchResult{container, mid, cid, resultType, artist, album, albumId, playable, name, imageUrl}

-- | A search result that can be played.
data Found = Found
  { name :: Text
  , artist :: Maybe Text
  , album :: Maybe Text
  , kind :: Text
  -- ^ The kind of item, such as @song@, @album@ or @artist@.
  , target :: Playable
  -- ^ What to put in the queue to play it.
  }
  deriving (Eq, Show, Generic)

instance FromJSON Found

-- | Turn a line of a search reply into something playable; 'Nothing'
--   when it cannot be played. An artist becomes the artist's tracks.
--
--   Tracks and artists are addressed the way Tidal does it; other
--   services are not covered yet.
toFound :: SourceId -> SearchResult -> Maybe Found
toFound sid r@(SearchResult{name, artist, album, resultType}) =
  case (r.playable, r.container, r.cid, r.mid, r.albumId) of
    _ | Just tracks <- artistTracks -> pure $ found (PlayContainer sid tracks)
    (False, _, _, _, _) -> Nothing
    (_, True, Just cid, _, _) -> pure $ found (PlayContainer sid cid)
    (_, False, _, Just mid, Just aid) ->
      let cid = ContainerId ("LIBALBUM-" <> aid)
       in pure $ found (PlayTrack sid cid mid)
    _ -> Nothing
 where
  found target = Found{name, artist, album, kind = resultType, target}
  artistTracks = do
    guard (resultType == "artist")
    ContainerId c <- r.cid
    let artistPrefix = "LIBARTIST-"
    artistId <- T.stripPrefix artistPrefix c
    pure $ ContainerId (artistPrefix <> "Tracks-" <> artistId)

-- | A playlist saved on the device.
data Playlist = Playlist
  { name :: Text
  , cid :: ContainerId
  -- ^ Its id on the device.
  , target :: Playable
  -- ^ What to put in the queue to play it.
  }
  deriving (Eq, Show)

instance FromJSON Playlist where
  parseJSON = withObject "Playlist" $ \obj -> do
    name <- decodeValue <$> obj .: "name"
    cid <- obj .: "cid"
    pure Playlist{name, cid, target = PlayContainer playlistSource cid}

-- | A radio station found on TuneIn.
data Station = Station
  { mid :: MediaId
  -- ^ Its id on TuneIn, such as @s138946@.
  , name :: Text
  , imageUrl :: Text
  -- ^ The address of its logo.
  }
  deriving (Eq, Show)

-- | Turn a line of a TuneIn search reply into a station; 'Nothing' when
--   it has no id to play it by.
toStation :: SearchResult -> Maybe Station
toStation (SearchResult{mid, name, imageUrl}) = do
  mediaId <- mid
  pure $ Station{mid = mediaId, name, imageUrl}
