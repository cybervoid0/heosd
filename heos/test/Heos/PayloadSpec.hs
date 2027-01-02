-- | Decoding the payloads the device sends into the records of 'Heos.Player'
--   and 'Heos.Media'. The fixtures are real replies from the MODEL 60n, so
--   these tests pin what the device actually sends, not what the spec says.
module Heos.PayloadSpec (spec) where

import Data.Aeson (FromJSON, Value, eitherDecodeFileStrict, eitherDecodeStrict, parseJSON)
import Data.Aeson.Types (parseEither)
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.List (find)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Heos.Internal (Envelope (..), trueFalse, yesNo)
import Heos.Types (
  ContainerId (..),
  Found (..),
  MediaId (..),
  MusicSource (..),
  Network (..),
  Playable (..),
  Player (..),
  PlayerId (..),
  QueueId (..),
  QueueItem (..),
  SearchCriteriaId (..),
  SearchCriterion (..),
  SearchKind (..),
  SearchResult (..),
  SourceId (..),
  Station (..),
  Track (..),
  criterionFor,
  stationCriteria,
  toFound,
  toStation,
 )
import System.FilePath ((</>))
import Test.Hspec

-- The payload of a recorded reply, or a failure if the file has none.
payloadOf :: FilePath -> IO Value
payloadOf file = do
  env <- eitherDecodeFileStrict @Envelope ("test/fixtures/responses" </> file)
  case env of
    Left err -> fail ("fixture " <> file <> ": " <> err)
    Right e -> maybe (fail ("fixture " <> file <> " has no payload")) pure e.payload

-- Decode a payload into the record under test; a parse failure fails the test
-- with aeson's message, which names the missing or mistyped key.
decodeAs :: (FromJSON a) => Value -> IO a
decodeAs = either fail pure . parseEither parseJSON

-- A value written by hand.
decodeText :: (FromJSON a) => ByteString -> IO a
decodeText = either fail pure . eitherDecodeStrict

-- One search result written by hand, for the corner cases the fixture lacks.
decodeResult :: ByteString -> IO SearchResult
decodeResult = either fail pure . eitherDecodeStrict

-- The source with this name, or a failure naming what's missing.
named :: Text -> [MusicSource] -> IO MusicSource
named n = maybe (fail ("no source named " <> T.unpack n)) pure . find ((== n) . (.name))

spec :: Spec
spec = do
  describe "Player" $ do
    it "decodes the one player of get_players" $ do
      players <- payloadOf "get_players.json" >>= decodeAs @[Player]
      map (.name) players `shouldBe` ["Marantz MODEL 60n"]
      map (.pid) players `shouldBe` [PlayerId (-1245882071)]
      map (.network) players `shouldBe` [WiFi]

    -- A home may have one speaker that says less about itself than the
    -- rest: no serial number, no line-out, a network nobody has heard of.
    -- The list of players must still come through.
    it "decodes a player without a serial number and a line-out" $ do
      p <- decodeText @Player "{\"name\": \"Rock %26 Roll\", \"pid\": 1, \"model\": \"HEOS 1\", \"version\": \"1.0\", \"ip\": \"192.168.1.20\", \"network\": \"unknown\"}"
      (p.name, p.network, p.lineout, p.serial) `shouldBe` ("Rock & Roll", UnknownNetwork, Nothing, Nothing)

    -- The example of a get_players reply in the specification has no address.
    it "decodes a player without an address and a network" $ do
      p <- decodeText @Player "{\"name\": \"Kitchen\", \"pid\": 1, \"model\": \"HEOS 1\", \"version\": \"1.0\"}"
      (p.ip, p.network) `shouldBe` (Nothing, UnknownNetwork)

    it "takes a network it does not know for an unknown one" $
      decodeText @Network "\"carrier pigeon\"" `shouldReturn` UnknownNetwork

  describe "MusicSource" $ do
    it "decodes every source of get_music_sources" $ do
      sources <- payloadOf "get_music_sources.json" >>= decodeAs @[MusicSource]
      map (.name) sources
        `shouldBe` ["TuneIn", "Deezer", "Tidal", "SoundCloud", "Amazon", "Qobuz", "Local Music", "Playlists", "History", "AUX Input", "Favorites"]

    -- The device writes availability as the strings "true"/"false", and
    -- names the account only on services you are signed in to.
    it "reads availability and the optional account name" $ do
      sources <- payloadOf "get_music_sources.json" >>= decodeAs @[MusicSource]
      tidal <- named "Tidal" sources
      tunein <- named "TuneIn" sources
      tidal.sid `shouldBe` SourceId 10
      tidal.available `shouldBe` True
      tidal.serviceUsername `shouldBe` Just "someone@example.com"
      tunein.available `shouldBe` False
      tunein.serviceUsername `shouldBe` Nothing

  describe "Track" $ do
    it "decodes a Tidal station from get_now_playing_media" $ do
      np <- payloadOf "now_playing.json" >>= decodeAs @Track
      np.trackType `shouldBe` "station"
      np.song `shouldBe` "Lebanese Blonde"
      np.station `shouldBe` Just "Lebanese Blonde"
      np.artist `shouldBe` "Thievery Corporation"
      np.mid `shouldBe` MediaId "1"
      np.qid `shouldBe` QueueId 1

    -- On air the song changes and the station stays. The mid is the address
    -- of the stream here, not the station's id: that one is in album_id.
    it "decodes a TuneIn station from get_now_playing_media" $ do
      np <- payloadOf "now_playing_station.json" >>= decodeAs @Track
      np.trackType `shouldBe` "station"
      np.station `shouldBe` Just "The Jazz Groove"
      np.song `shouldBe` "Alone Together"
      np.artist `shouldBe` "Bobby Timmons"
      np.albumId `shouldBe` Just "s138946"
      np.sid `shouldBe` SourceId 3

    it "decodes a track without an album id, and undoes the escaping" $ do
      t <- decodeText @Track "{\"type\": \"station\", \"song\": \"R%26B\", \"station\": \"Soul %26 Funk\", \"album\": \"100%25\", \"artist\": \"Q %3D A\", \"image_url\": \"\", \"mid\": \"s1\", \"qid\": 1, \"sid\": 3}"
      t.albumId `shouldBe` Nothing
      (t.song, t.station, t.album, t.artist) `shouldBe` ("R&B", Just "Soul & Funk", "100%", "Q = A")

    it "decodes a stopped TuneIn station: no artist, still the station" $ do
      np <- payloadOf "now_playing_station_stopped.json" >>= decodeAs @Track
      np.station `shouldBe` Just "The Jazz Groove"
      np.artist `shouldBe` ""

  describe "SearchResult" $ do
    it "decodes all fifty songs of a browse/search reply" $ do
      found <- payloadOf "search_ok_computer.json" >>= decodeAs @[SearchResult]
      length found `shouldBe` 50
      map (.resultType) found `shouldSatisfy` all (== "song")

    it "reads a song: mid and album present, cid absent" $ do
      found <- payloadOf "search_ok_computer.json" >>= decodeAs @[SearchResult]
      first <- case found of
        r : _ -> pure r
        [] -> fail "no search results"
      first.name `shouldBe` "ok computer"
      first.container `shouldBe` False
      first.playable `shouldBe` True
      first.mid `shouldBe` Just (MediaId "443242295")
      first.cid `shouldBe` Nothing
      first.artist `shouldBe` Just "Sef"
      first.album `shouldBe` Just "lieve monsters"

    -- A container (album, playlist) has a cid and no mid, and may lack the
    -- song-only fields. Not in the recorded replies yet, so hand-written
    -- from the spec's shape.
    it "reads a container: cid present, song-only fields absent" $ do
      let json = "{\"container\": \"yes\", \"cid\": \"77\", \"type\": \"album\", \"playable\": \"yes\", \"name\": \"OK Computer\", \"image_url\": \"x\", \"artist\": \"Radiohead\"}"
      r <- either fail pure (eitherDecodeStrict @SearchResult json)
      r.container `shouldBe` True
      r.cid `shouldBe` Just (ContainerId "77")
      r.mid `shouldBe` Nothing
      r.album `shouldBe` Nothing
      r.albumId `shouldBe` Nothing

  -- A queue item is thinner than now_playing_media: no type, no sid, no
  -- station. The fixture is the recorded queue of 75 Tidal tracks.
  describe "QueueItem" $ do
    it "decodes every item of the recorded queue" $ do
      items <- payloadOf "get_queue.json" >>= decodeAs @[QueueItem]
      length items `shouldBe` 75
      map (.qid) (take 3 items) `shouldBe` map QueueId [1, 2, 3]

    it "keeps what the device sends: song, album, artist, ids" $ do
      items <- payloadOf "get_queue.json" >>= decodeAs @[QueueItem]
      case items of
        i : _ -> do
          i.song `shouldBe` "Heaven's Gonna Burn Your Eyes"
          i.album `shouldBe` "The Richest Man In Babylon"
          i.artist `shouldBe` "Thievery Corporation"
          i.mid `shouldBe` MediaId "496328267"
          i.albumId `shouldBe` "496328266"
        [] -> expectationFailure "empty queue"

  -- The criteria are per source: the device says which scid means what.
  describe "criterionFor" $ do
    it "finds the scid of each kind in the Tidal criteria reply" $ do
      crits <- payloadOf "search_criteria.json" >>= decodeAs @[SearchCriterion]
      map (`criterionFor` crits) [ArtistKind, AlbumKind, TrackKind, PlaylistKind]
        `shouldBe` map (Just . SearchCriteriaId) [1, 2, 3, 6]

    it "finds nothing when the source offers no criteria" $
      criterionFor TrackKind [] `shouldBe` Nothing

  -- From what the device sent to what can be played. Every address goes back
  -- as it came: each service writes them in its own way.
  describe "toFound" $ do
    let targets sid file = map (.target) . mapMaybe (toFound (SourceId sid)) <$> (payloadOf file >>= decodeAs @[SearchResult])

    it "turns every searched song into a track" $ do
      results <- payloadOf "search_ok_computer.json" >>= decodeAs @[SearchResult]
      let found = mapMaybe (toFound (SourceId 10)) results
      length found `shouldBe` 50
      map (.kind) found `shouldSatisfy` all (== "song")
      case found of
        f : _ -> do
          f.name `shouldBe` "ok computer"
          f.artist `shouldBe` Just "Sef"
          f.target `shouldBe` PlayTrack (SourceId 10) (MediaId "443242295")
        [] -> expectationFailure "no results"

    it "takes the songs of Qobuz and Deezer by their ids alone" $ do
      (take 1 <$> targets 30 "qobuz_search_track.json") `shouldReturn` [PlayTrack (SourceId 30) (MediaId "13176083")]
      (take 1 <$> targets 5 "deezer_search_track.json") `shouldReturn` [PlayTrack (SourceId 5) (MediaId "2711778")]

    -- SoundCloud's ids have colons in them, and its tracks no album.
    it "takes the songs of SoundCloud, which are on no album" $ do
      found <- mapMaybe (toFound (SourceId 9)) <$> (payloadOf "soundcloud_search_track.json" >>= decodeAs @[SearchResult])
      take 1 [(f.artist, f.album, f.target) | f <- found] `shouldBe` [(Just "Tycho", Nothing, PlayTrack (SourceId 9) (MediaId "soundcloud:tracks:115300435"))]

    it "takes an album by the address the service gave it" $ do
      (take 1 <$> targets 5 "deezer_search_album.json") `shouldReturn` [PlayContainer (SourceId 5) (ContainerId "Albums-262078")]
      (take 1 <$> targets 30 "qobuz_search_album.json") `shouldReturn` [PlayContainer (SourceId 30) (ContainerId "5099749522428-TYPE-album")]

    -- Qobuz marks its albums and playlists playable=no. Tried live: the
    -- device takes them all the same.
    it "keeps the albums and playlists that Qobuz marks unplayable" $ do
      (length <$> targets 30 "qobuz_search_album.json") `shouldReturn` 3
      (length <$> targets 30 "qobuz_search_playlist.json") `shouldReturn` 3

    it "turns an artist of any service into PlayArtist" $ do
      (take 1 <$> targets 10 "search_artist.json") `shouldReturn` [PlayArtist (SourceId 10) (ContainerId "LIBARTIST-64518")]
      (take 1 <$> targets 5 "deezer_search_artist.json") `shouldReturn` [PlayArtist (SourceId 5) (ContainerId "Artists-399")]
      (take 1 <$> targets 30 "qobuz_search_artist.json") `shouldReturn` [PlayArtist (SourceId 30) (ContainerId "43840-TYPE-artist")]

    it "drops a song the device marks unplayable" $ do
      r <- decodeResult "{\"container\": \"no\", \"mid\": \"5\", \"album_id\": \"7\", \"type\": \"song\", \"playable\": \"no\", \"name\": \"x\", \"image_url\": \"x\"}"
      toFound (SourceId 10) r `shouldBe` Nothing

    it "drops a song without a mid" $ do
      r <- decodeResult "{\"container\": \"no\", \"album_id\": \"7\", \"type\": \"song\", \"playable\": \"yes\", \"name\": \"x\", \"image_url\": \"x\"}"
      toFound (SourceId 10) r `shouldBe` Nothing

    it "drops a container without a cid" $ do
      r <- decodeResult "{\"container\": \"yes\", \"type\": \"album\", \"playable\": \"yes\", \"name\": \"x\", \"image_url\": \"x\"}"
      toFound (SourceId 10) r `shouldBe` Nothing

  describe "toStation" $ do
    it "turns every line of a TuneIn search into a station" $ do
      results <- payloadOf "search_station.json" >>= decodeAs @[SearchResult]
      let stations = mapMaybe toStation results
      length stations `shouldBe` 10
      take 1 stations
        `shouldBe` [Station{mid = MediaId "s328971", name = "One Jazz", imageUrl = "http://cdn-profiles.tunein.com/s328971/images/logoq.png?t=1"}]

    -- As the device sent them live: a name comes escaped, and so may an
    -- id. The name is for people and is read; the id goes back to the
    -- device, which expects it exactly as it was.
    it "undoes the escaping of a name, and leaves an id alone" $ do
      r <- decodeResult "{\"container\": \"yes\", \"cid\": \"Browse.ashx%3Fc%3Dlocal%26render%3Djson\", \"type\": \"container\", \"playable\": \"yes\", \"name\": \"R%26B\", \"artist\": \"A %26 B\", \"image_url\": \"logo.png?t=1\"}"
      (r.name, r.artist, r.cid, r.imageUrl) `shouldBe` ("R&B", Just "A & B", Just (ContainerId "Browse.ashx%3Fc%3Dlocal%26render%3Djson"), "logo.png?t=1")

    it "undoes the escaping of a station's name" $ do
      r <- decodeResult "{\"container\": \"no\", \"mid\": \"s191621\", \"type\": \"station\", \"playable\": \"yes\", \"name\": \"JAZZ RADIO JAZZ %26 CLASSIQUE\", \"image_url\": \"\"}"
      (.name) <$> toStation r `shouldBe` Just "JAZZ RADIO JAZZ & CLASSIQUE"

    it "drops a line without a mid: there is nothing to play it by" $ do
      r <- decodeResult "{\"container\": \"no\", \"type\": \"station\", \"playable\": \"yes\", \"name\": \"x\", \"image_url\": \"\"}"
      toStation r `shouldBe` Nothing

    -- The number is a constant in the library, so check it against what
    -- TuneIn itself lists.
    it "stationCriteria is the one way TuneIn can be searched" $ do
      crits <- payloadOf "search_criteria_tunein.json" >>= decodeAs @[SearchCriterion]
      [(c.name, c.scid) | c <- crits] `shouldBe` [("Station", stationCriteria)]

  -- Two spellings of yes in one protocol: search results say "yes"/"no",
  -- sources say "true"/"false". Each parser accepts only its own.
  describe "yesNo and trueFalse" $ do
    it "yesNo reads yes and no" $
      map (parseEither yesNo) ["yes", "no"] `shouldBe` [Right True, Right False]
    it "yesNo rejects true/false" $
      parseEither yesNo "true" `shouldSatisfy` isLeft
    it "trueFalse reads true and false" $
      map (parseEither trueFalse) ["true", "false"] `shouldBe` [Right True, Right False]
    it "trueFalse rejects yes/no" $
      parseEither trueFalse "yes" `shouldSatisfy` isLeft
