{-# LANGUAGE StandaloneDeriving #-}

-- |
-- Module      : Heos.Command.Heos
-- Description : Every HEOS command as a typed value
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- A command is a value of 'Command'; its type says what the reply gives.
-- This module also writes a command as the line the device expects, and
-- reads the reply into the promised type.
module Heos.Command.Heos (
  -- * Commands
  Command (..),
  ServiceOption (..),
  Range (..),
  Page (..),
  QuickSelectId (..),
  InputName (..),

  -- * Writing a command and reading its reply
  renderCommand,
  commandParts,
  decodeReply,
) where

import Control.Monad (mfilter)
import Data.Aeson (FromJSON, Value (Object))
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Heos.Envelope.Heos (Envelope (..), decodePayload, fromMessage, getAccount)
import Heos.Error (CommandError (..))
import Heos.ToParam (ToParam (..), fromParam, (.=), (.=?))
import Heos.Types (Account (..), ContainerId, Credentials (..), GroupId, MediaId, MusicSource, OnOff, PlayState, Player, PlayerId, Playlist, QueueId, QueueItem, QueueMode, RepeatMode, SearchCriteriaId, SearchCriterion, SearchResult, SourceId (..), Track, UpdateState, parseUpdateState, playlistSource)
import Heos.Url (UrlPair, renderCommandUrl)
import Text.Read (readMaybe)

-- | A part of a list, by the positions of its first and last items,
--   counted from 0.
data Range = Range {start :: Int, end :: Int} deriving (Show, Eq)

instance ToParam Range where
  toParam (Range start end) = toParam [start, end]

-- | A part of a list, and how long the whole list is. The device sends
--   at most 100 items in one reply.
data Page a = Page
  { items :: [a]
  , total :: Maybe Int
  -- ^ How many items the whole list has; 'Nothing' when the device does
  --   not say.
  }
  deriving (Show, Eq)

-- | The number of a quick select, from 1 to 6.
newtype QuickSelectId = QuickSelectId Int deriving (Show, Eq)

instance ToParam QuickSelectId where
  toParam (QuickSelectId n) = toParam n

-- | The name of an input, such as @inputs\/aux_in_1@ or
--   @inputs\/hdmi_arc_1@.
newtype InputName = InputName Text deriving (Show, Eq)

instance ToParam InputName where
  toParam (InputName name) = name

-- | What a music service can be asked to do with an item (section
--   4.4.19).
data ServiceOption
  = -- | Add a track to the library.
    AddTrackToLibrary SourceId MediaId
  | -- | Add an album to the library.
    AddAlbumToLibrary SourceId ContainerId
  | -- | Add a station to the library.
    AddStationToLibrary SourceId MediaId
  | -- | Add a playlist to the library under this name.
    AddPlaylistToLibrary SourceId ContainerId Text
  | -- | Remove a track from the library.
    RemoveTrackFromLibrary SourceId MediaId
  | -- | Remove an album from the library.
    RemoveAlbumFromLibrary SourceId ContainerId
  | -- | Remove a station from the library.
    RemoveStationFromLibrary SourceId MediaId
  | -- | Remove a playlist from the library.
    RemovePlaylistFromLibrary SourceId ContainerId
  | -- | Like what this player is playing.
    ThumbsUp SourceId PlayerId
  | -- | Dislike what this player is playing.
    ThumbsDown SourceId PlayerId
  | -- | Create a station from a name.
    CreateStation SourceId Text (Maybe SearchCriteriaId) (Maybe Range)
  | -- | Add what this player is playing to the favorites.
    AddNowPlayingToFavorites PlayerId
  | -- | Add a station to the favorites under this name.
    AddStationToFavorites SourceId MediaId Text
  | -- | Remove a station from the favorites.
    RemoveFromFavorites MediaId
  deriving (Show, Eq)

-- | A HEOS command; the type parameter is what its reply gives. The
--   numbers are the sections of the
--   <https://web.archive.org/web/20240715054710/https://rn.dmglobal.com/usmodel/HEOS_CLI_ProtocolSpecification-Version-1.17.pdf HEOS CLI protocol specification>,
--   version 1.17.
--
--   History (4.4.16) is read with 'BrowseSource' and 'BrowseContainer'.
data Command a where
  -- | 4.1.1. Switch the events from the device on or off.
  RegisterForChangeEvents :: OnOff -> Command ()
  -- | 4.1.2. The account the device is signed in to.
  AccountCheck :: Command (Maybe Account)
  -- | 4.1.3. Sign in to a HEOS account.
  AccountSignIn :: Credentials -> Command (Maybe Account)
  -- | 4.1.4. Sign out of the HEOS account.
  AccountSignOut :: Command ()
  -- | 4.1.5. Do nothing; shows that the connection is alive.
  HeartBeat :: Command ()
  -- | 4.1.6. Restart the device.
  Reboot :: Command ()
  -- | 4.1.7. Switch readable formatting of the replies on or off.
  PrettifyJson :: OnOff -> Command ()
  -- | 4.2.1. Every player the device knows of.
  GetPlayers :: Command [Player]
  -- | 4.2.2. One player.
  GetPlayerInfo :: PlayerId -> Command Player
  -- | 4.2.3. Whether the player plays, is paused or is stopped.
  GetPlayState :: PlayerId -> Command PlayState
  -- | 4.2.4. Play, pause or stop.
  SetPlayState :: PlayerId -> PlayState -> Command ()
  -- | 4.2.5. The track that is playing; 'Nothing' when none is.
  GetNowPlayingMedia :: PlayerId -> Command (Maybe Track)
  -- | 4.2.6. The volume, from 0 to 100.
  GetVolume :: PlayerId -> Command Int
  -- | 4.2.7. Set the volume, from 0 to 100.
  SetVolume :: PlayerId -> Int -> Command ()
  -- | 4.2.8. Raise the volume by a step from 1 to 10.
  VolumeUp :: PlayerId -> Int -> Command ()
  -- | 4.2.9. Lower the volume by a step from 1 to 10.
  VolumeDown :: PlayerId -> Int -> Command ()
  -- | 4.2.10. Whether the player is muted.
  GetMute :: PlayerId -> Command OnOff
  -- | 4.2.11. Mute or unmute.
  SetMute :: PlayerId -> OnOff -> Command ()
  -- | 4.2.12. Switch mute to the other position.
  ToggleMute :: PlayerId -> Command ()
  -- | 4.2.13. The repeat mode, and whether shuffle is on.
  GetPlayMode :: PlayerId -> Command (RepeatMode, OnOff)
  -- | 4.2.14. Set the repeat mode and shuffle.
  SetPlayMode :: PlayerId -> RepeatMode -> OnOff -> Command ()
  -- | 4.2.15. The queue from its start, or a part of it: up to 100 tracks.
  GetQueue :: PlayerId -> (Maybe Range) -> Command (Page QueueItem)
  -- | 4.2.16. Play a track of the queue.
  PlayQueueItem :: PlayerId -> QueueId -> Command ()
  -- | 4.2.17. Remove tracks from the queue.
  RemoveFromQueue :: PlayerId -> [QueueId] -> Command ()
  -- | 4.2.18. Save the queue as a playlist with this name.
  SaveQueue :: PlayerId -> Text -> Command ()
  -- | 4.2.19. Empty the queue.
  ClearQueue :: PlayerId -> Command ()
  -- | 4.2.20. Move tracks of the queue to a new place.
  MoveQueue :: PlayerId -> [QueueId] -> QueueId -> Command ()
  -- | 4.2.21. Play the next track.
  PlayNext :: PlayerId -> Command ()
  -- | 4.2.22. Play the previous track.
  PlayPrevious :: PlayerId -> Command ()
  -- | 4.2.23. Save the current state as a quick select.
  SetQuickSelect :: PlayerId -> QuickSelectId -> Command ()
  -- | 4.2.24. Recall a quick select.
  PlayQuickSelect :: PlayerId -> QuickSelectId -> Command ()
  -- | 4.2.25. Ask for the quick selects. The reply is not read yet.
  GetQuickSelects :: PlayerId -> (Maybe QuickSelectId) -> Command ()
  -- | 4.2.26. Whether a firmware update is waiting.
  CheckUpdate :: PlayerId -> Command UpdateState
  -- | 4.3.1. Every group of players, as the device sends it.
  GetGroups :: Command Envelope
  -- | 4.3.2. One group, as the device sends it.
  GetGroupInfo :: GroupId -> Command Envelope
  -- | 4.3.3. Group players under a leader; no members ungroups.
  SetGroup :: PlayerId -> [PlayerId] -> Command ()
  -- | 4.3.4. The volume of a group.
  GetGroupVolume :: GroupId -> Command Int
  -- | 4.3.5. Set the volume of a group.
  SetGroupVolume :: GroupId -> Int -> Command ()
  -- | 4.3.6. Raise the volume of a group by a step.
  GroupVolumeUp :: GroupId -> Int -> Command ()
  -- | 4.3.7. Lower the volume of a group by a step.
  GroupVolumeDown :: GroupId -> Int -> Command ()
  -- | 4.3.8. Whether a group is muted.
  GetGroupMute :: GroupId -> Command OnOff
  -- | 4.3.9. Mute or unmute a group.
  SetGroupMute :: GroupId -> OnOff -> Command ()
  -- | 4.3.10. Switch the mute of a group to the other position.
  ToggleGroupMute :: GroupId -> Command ()
  -- | 4.4.1. Every music source.
  GetMusicSources :: Command [MusicSource]
  -- | 4.4.2. One music source.
  GetSourceInfo :: SourceId -> Command (Maybe MusicSource)
  -- | 4.4.3. What a source holds, as the device sends it.
  BrowseSource :: SourceId -> Command Envelope
  -- | 4.4.4. What a container holds, as the device sends it.
  BrowseContainer :: SourceId -> ContainerId -> (Maybe Range) -> Command [SearchResult]
  -- | 4.4.5. The ways a source can be searched.
  GetSearchCriteria :: SourceId -> Command [SearchCriterion]
  -- | 4.4.6. Search a source for a text.
  Search :: SourceId -> Text -> SearchCriteriaId -> (Maybe Range) -> Command [SearchResult]
  -- | 4.4.7. Play a station by its id, such as @s138946@. The
  --   specification also lists the station's name as a parameter. It is
  --   left out here: a MODEL 60n plays TuneIn stations without it.
  PlayStation :: PlayerId -> SourceId -> (Maybe ContainerId) -> MediaId -> Command Envelope
  -- | 4.4.8. Play a favorite by its number.
  PlayPreset :: PlayerId -> Int -> Command ()
  -- | 4.4.9. Play an input. The optional player is another speaker
  --   whose input to play.
  PlayInput :: PlayerId -> (Maybe PlayerId) -> InputName -> Command ()
  -- | 4.4.10. Play a stream by its address.
  PlayUrl :: PlayerId -> Text -> Command ()
  -- | 4.4.11. Add a container to the queue.
  AddContainerToQueue :: PlayerId -> SourceId -> ContainerId -> QueueMode -> Command ()
  -- | 4.4.12. Add a track to the queue. The specification asks for the
  --   container as well; the track is found without it.
  AddTrackToQueue :: PlayerId -> SourceId -> (Maybe ContainerId) -> MediaId -> QueueMode -> Command ()
  -- | 4.4.13. The saved playlists from the first, or a part of them: up
  --   to 50 or 100.
  GetPlaylists :: (Maybe Range) -> Command (Page Playlist)
  -- | 4.4.14. Rename a playlist.
  RenamePlaylist :: SourceId -> ContainerId -> Text -> Command ()
  -- | 4.4.15. Delete a playlist.
  DeletePlaylist :: SourceId -> ContainerId -> Command ()
  -- | 4.4.17. Ask for the metadata of an album.
  RetrieveMetadata :: SourceId -> ContainerId -> Command ()
  -- | 4.4.19. Ask a music service to do something with an item.
  SetServiceOption :: ServiceOption -> Command ()

deriving stock instance Show (Command a)

-- | Read the reply to a command into the type the command promises;
--   'Unreadable' when the reply does not fit.
decodeReply :: Envelope -> Command a -> Either CommandError a
decodeReply env = \case
  RegisterForChangeEvents{} -> pure ()
  AccountCheck -> pure . getAccount $ env
  AccountSignIn{} -> pure . getAccount $ env
  AccountSignOut -> pure ()
  HeartBeat -> pure ()
  Reboot -> pure ()
  PrettifyJson{} -> pure ()
  GetPlayers -> decodePayload env
  GetPlayerInfo{} -> decodePayload env
  GetPlayState{} -> fromMessage "state" fromParam env
  SetPlayState{} -> pure ()
  GetNowPlayingMedia{} -> case env.payload of
    Nothing -> pure Nothing
    Just (Object fields) | null fields -> pure Nothing
    Just _ -> Just <$> decodePayload env
  GetVolume{} -> fromMessage "level" readText env
  SetVolume{} -> pure ()
  VolumeUp{} -> pure ()
  VolumeDown{} -> pure ()
  GetMute{} -> fromMessage "state" fromParam env
  SetMute{} -> pure ()
  ToggleMute{} -> pure ()
  GetPlayMode{} -> (,) <$> fromMessage "repeat" fromParam env <*> fromMessage "shuffle" fromParam env
  SetPlayMode{} -> pure ()
  GetQueue{} -> decodePage
  PlayQueueItem{} -> pure ()
  RemoveFromQueue{} -> pure ()
  SaveQueue{} -> pure ()
  ClearQueue{} -> pure ()
  MoveQueue{} -> pure ()
  PlayNext{} -> pure ()
  PlayPrevious{} -> pure ()
  SetQuickSelect{} -> pure ()
  PlayQuickSelect{} -> pure ()
  GetQuickSelects{} -> pure ()
  CheckUpdate{} -> do
    fields <- decodePayload @(Map Text Text) env
    inPayload "update" (Map.lookup "update" fields >>= parseUpdateState)
  GetGroups -> pure env
  GetGroupInfo{} -> pure env
  SetGroup{} -> pure ()
  GetGroupVolume{} -> fromMessage "level" readText env
  SetGroupVolume{} -> pure ()
  GroupVolumeUp{} -> pure ()
  GroupVolumeDown{} -> pure ()
  GetGroupMute{} -> fromMessage "state" fromParam env
  SetGroupMute{} -> pure ()
  ToggleGroupMute{} -> pure ()
  GetMusicSources -> decodePayload env
  GetSourceInfo{} -> decodePayload env
  BrowseSource{} -> pure env
  BrowseContainer{} -> decodePayload env
  GetSearchCriteria{} -> decodePayload env
  Search{} -> decodePayload env
  PlayStation{} -> pure env
  PlayPreset{} -> pure ()
  PlayInput{} -> pure ()
  PlayUrl{} -> pure ()
  AddContainerToQueue{} -> pure ()
  AddTrackToQueue{} -> pure ()
  GetPlaylists{} -> decodePage
  RenamePlaylist{} -> pure ()
  DeletePlaylist{} -> pure ()
  RetrieveMetadata{} -> pure ()
  SetServiceOption{} -> pure ()
 where
  readText :: (Read a) => Text -> Maybe a
  readText = readMaybe . T.unpack
  -- "count=0" next to items means that their number is not known: see 4.4.4
  -- of the specification.
  decodePage :: (FromJSON b) => Either CommandError (Page b)
  decodePage = do
    items <- decodePayload env
    let count = either (const Nothing) Just (fromMessage "count" readText env)
    pure Page{items, total = if null items then count else mfilter (> 0) count}
  inPayload key = maybe (Left . Unreadable $ "no " <> key <> " in payload") Right

-- | The bytes to send for a command, with the line ending. Takes the
--   sequence number that the device echoes in its reply.
--
-- > renderCommand 7 (SetVolume (PlayerId 1) 15)
-- >   == "heos://player/set_volume?pid=1&level=15&SEQUENCE=7\r\n"
renderCommand :: Int -> Command a -> ByteString
renderCommand seqNo cmd =
  encodeUtf8 (renderCommandUrl ("heos://" <> path) (pairs <> ["SEQUENCE" .= seqNo]) <> "\r\n")
 where
  (path, pairs) = commandParts cmd

-- | The path of a command and its parameters.
--
-- > commandParts (SetVolume (PlayerId 1) 15)
-- >   -- ("player/set_volume", pid=1, level=15)
commandParts :: Command a -> (Text, [UrlPair])
commandParts = \case
  RegisterForChangeEvents onOff -> ("system/register_for_change_events", ["enable" .= onOff])
  AccountCheck -> ("system/check_account", [])
  AccountSignIn (Credentials un pw) -> ("system/sign_in", ["un" .= un, "pw" .= pw])
  AccountSignOut -> ("system/sign_out", [])
  HeartBeat -> ("system/heart_beat", [])
  Reboot -> ("system/reboot", [])
  PrettifyJson onOff -> ("system/prettify_json_response", ["enable" .= onOff])
  GetPlayers -> ("player/get_players", [])
  GetPlayerInfo p -> ("player/get_player_info", [pid p])
  GetPlayState p -> ("player/get_play_state", [pid p])
  SetPlayState p state -> ("player/set_play_state", [pid p, "state" .= state])
  GetNowPlayingMedia p -> ("player/get_now_playing_media", [pid p])
  GetVolume p -> ("player/get_volume", [pid p])
  SetVolume p level -> ("player/set_volume", [pid p, "level" .= level])
  VolumeUp p step -> ("player/volume_up", [pid p, "step" .= step])
  VolumeDown p step -> ("player/volume_down", [pid p, "step" .= step])
  GetMute p -> ("player/get_mute", [pid p])
  SetMute p onOff -> ("player/set_mute", [pid p, "state" .= onOff])
  ToggleMute p -> ("player/toggle_mute", [pid p])
  GetPlayMode p -> ("player/get_play_mode", [pid p])
  SetPlayMode p repeatMode shuffle -> ("player/set_play_mode", [pid p, "repeat" .= repeatMode, "shuffle" .= shuffle])
  GetQueue p range -> ("player/get_queue", [pid p] <> ("range" .=? range))
  PlayQueueItem p qid -> ("player/play_queue", [pid p, "qid" .= qid])
  RemoveFromQueue p qids -> ("player/remove_from_queue", [pid p, "qid" .= qids])
  SaveQueue p name -> ("player/save_queue", [pid p, "name" .= name])
  ClearQueue p -> ("player/clear_queue", [pid p])
  MoveQueue p sqids dqid -> ("player/move_queue_item", [pid p, "sqid" .= sqids, "dqid" .= dqid])
  PlayNext p -> ("player/play_next", [pid p])
  PlayPrevious p -> ("player/play_previous", [pid p])
  SetQuickSelect p qsid -> ("player/set_quickselect", [pid p, "id" .= qsid])
  PlayQuickSelect p qsid -> ("player/play_quickselect", [pid p, "id" .= qsid])
  GetQuickSelects p qsid -> ("player/get_quickselects", [pid p] <> ("id" .=? qsid))
  CheckUpdate p -> ("player/check_update", [pid p])
  GetGroups -> ("group/get_groups", [])
  GetGroupInfo g -> ("group/get_group_info", [gid g])
  SetGroup leader members -> ("group/set_group", ["pid" .= (leader : members)])
  GetGroupVolume g -> ("group/get_volume", [gid g])
  SetGroupVolume g level -> ("group/set_volume", [gid g, "level" .= level])
  GroupVolumeUp g step -> ("group/volume_up", [gid g, "step" .= step])
  GroupVolumeDown g step -> ("group/volume_down", [gid g, "step" .= step])
  GetGroupMute g -> ("group/get_mute", [gid g])
  SetGroupMute g onOff -> ("group/set_mute", [gid g, "state" .= onOff])
  ToggleGroupMute g -> ("group/toggle_mute", [gid g])
  GetMusicSources -> ("browse/get_music_sources", [])
  GetSourceInfo s -> ("browse/get_source_info", [sid s])
  BrowseSource s -> ("browse/browse", [sid s])
  BrowseContainer s c range -> ("browse/browse", [sid s, cid c] <> ("range" .=? range))
  GetSearchCriteria s -> ("browse/get_search_criteria", [sid s])
  Search s search scid range -> ("browse/search", [sid s, "search" .= search, "scid" .= scid] <> ("range" .=? range))
  PlayStation p s c m ->
    ("browse/play_stream", [pid p, sid s] <> ("cid" .=? c) <> [mid m])
  PlayPreset p preset -> ("browse/play_preset", [pid p, "preset" .= preset])
  PlayInput p spid input -> ("browse/play_input", [pid p] <> ("spid" .=? spid) <> ["input" .= input])
  PlayUrl p url -> ("browse/play_stream", [pid p, "url" .= url])
  AddContainerToQueue p s c aid ->
    ("browse/add_to_queue", [pid p, sid s, cid c, "aid" .= aid])
  AddTrackToQueue p s c m aid ->
    ("browse/add_to_queue", [pid p, sid s] <> foldMap (pure . cid) c <> [mid m, "aid" .= aid])
  GetPlaylists range -> ("browse/browse", [sid playlistSource] <> ("range" .=? range))
  RenamePlaylist s c name -> ("browse/rename_playlist", [sid s, cid c, "name" .= name])
  DeletePlaylist s c -> ("browse/delete_playlist", [sid s, cid c])
  RetrieveMetadata s c -> ("browse/retrieve_metadata", [sid s, cid c])
  SetServiceOption opt -> ("browse/set_service_option", serviceOptionParams opt)

-- The parameters of 4.4.19, in the order of the specification's examples.
serviceOptionParams :: ServiceOption -> [UrlPair]
serviceOptionParams = \case
  AddTrackToLibrary s m -> [sid s, option 1, mid m]
  AddAlbumToLibrary s c -> [sid s, option 2, cid c]
  AddStationToLibrary s m -> [sid s, option 3, mid m]
  AddPlaylistToLibrary s c name -> [sid s, option 4, cid c, "name" .= name]
  RemoveTrackFromLibrary s m -> [sid s, option 5, mid m]
  RemoveAlbumFromLibrary s c -> [sid s, option 6, cid c]
  RemoveStationFromLibrary s m -> [sid s, option 7, mid m]
  RemovePlaylistFromLibrary s c -> [sid s, option 8, cid c]
  ThumbsUp s p -> [sid s, option 11, pid p]
  ThumbsDown s p -> [sid s, option 12, pid p]
  CreateStation s name scid range ->
    [sid s, option 13, "name" .= name] <> ("scid" .=? scid) <> ("range" .=? range)
  AddNowPlayingToFavorites p -> [option 19, pid p]
  AddStationToFavorites s m name -> [sid s, option 19, mid m, "name" .= name]
  RemoveFromFavorites m -> [option 20, mid m]

option :: Int -> UrlPair
option n = "option" .= n

pid :: PlayerId -> UrlPair
pid p = "pid" .= p

sid :: SourceId -> UrlPair
sid s = "sid" .= s

cid :: ContainerId -> UrlPair
cid c = "cid" .= c

gid :: GroupId -> UrlPair
gid g = "gid" .= g

mid :: MediaId -> UrlPair
mid m = "mid" .= m
