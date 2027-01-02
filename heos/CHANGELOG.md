# Revision history for heos

## 0.7.0.0 -- 2027-01-02

The program chooses the music service to search. Before, it was the first one
the device called available, which might be the wrong one of two, and the device
may call a service unavailable long after somebody has signed in to it.

New:

* `getServices` lists the music services that can be searched, `findService`
  gives one by its name, and `isSignedIn` asks it whether somebody is signed in.
* Search and the queue work with Qobuz, Deezer and SoundCloud, and not only with
  Tidal. An artist is now played on Tidal, Qobuz and Deezer. Albums and
  playlists of Qobuz, which the device marks unplayable and takes all the same,
  are found.

Changed:

* `search` takes the service first: `search service.sid AlbumKind "Kind of Blue"`.
* `PlayTrack` has no container any more: a track is found by its own id.
* `PlayArtist` is new in `Playable`. The tracks of an artist are looked up on
  the device when the artist is played.
* `AddTrackToQueue` takes `Maybe ContainerId`, and `BrowseContainer` answers with
  `[SearchResult]`.
* `CommandError` has `NotSignedIn`, `NotSearchable` and `NoTracks`, and no
  `NowhereToSearch`. A command of any kind that is refused for want of an
  account now fails with `NotSignedIn`, and not with `Refused (Just 8)` or
  `Refused (Just 12)`.

## 0.6.1.0 -- 2027-01-02

Nothing changes for programs written for 0.6.0.0.

* Works on Windows. The search for devices never ended there, and a dropped
  connection was not opened again: a wait on a socket could be ended neither
  by a timeout nor by a cancellation. The search goes out from every network
  card: left to choose one, Windows may send it nowhere.

## 0.6.0.0 -- 2027-01-01

New:

* `playerName` in `HeosParams`: the player to control, by its name in the
  HEOS app, in any letter case. `Nothing` takes the first one, as before.
  When nobody has that name, connecting fails with the new
  `PlayerNotFound`, which lists the names there are.
* Power goes to the chosen player, which may be another device than the one
  the library is connected to. When the device does not say the address of
  that player, there is no power control, unless it is the only player: then
  it is the device the library is connected to.
* `showQueue` and `getPlaylists` return the whole list. The device gives at
  most 100 items at a time; the rest used to be missing. A list that changes
  while it is read is read again. When the device gives only a part of a long
  list whatever it is asked, `showQueue` returns that part, and
  `getPlaylists` throws `Unreadable`: a playlist that is not seen may have the
  name of the one about to be deleted.
* `search` asks the device anew when it knows of no service to search. One
  that was busy when the library connected could not be searched until the
  next reconnect.
* `askVolume`: like `getVolume`, but asked from the device itself.
* `reopenDelay` in `AvrParams`: how long to wait before the control line is
  tried again.

Changed types:

* `Player`: `ip`, `lineout` and `serial` are `Maybe`, and `Network` has
  `UnknownNetwork`. One speaker without a serial number used to make the
  whole list of players unreadable.
* `Track`: `albumId` is `Maybe`.
* `GetQueue` and `GetPlaylists` reply with a `Page`: the items, and how many
  there are in all, when the device says so. `GetPlaylists` takes a `Range`.

Removed:

* `fadeOut`. What to do when the connection drops half way, or when somebody
  turns the knob meanwhile, is for your program to decide: use `setVolume`
  and `stop`.

Fixed:

* When the receiver closes the control line (telnet), the HEOS connection
  stays, and the line opens again by itself. Until then the power actions
  throw `AvrUnavailable`; when the line drops after a command went out, they
  throw the new `AvrLineDropped`, since the receiver may have carried it out.
  Without a control line in the parameters they throw the new `AvrDisabled`.
* Connecting to an address that does not answer gives up after
  `commandTimeout` instead of the system's minute or more.
* A reply that comes too late no longer passes for that of the next command
  of the same name: after a `GetVolume` without an answer, the next one could
  give the volume from before. The connection is made anew then. Nor does a
  reply about another player.
* A cancelled command no longer leaves half a line behind, nor its reply for
  the next one.
* A cancelled `queueNext`, `queueLast` or `playAll` no longer lets the next one
  in before the device has taken the item. Two at a time restart the network
  module of a MODEL 60n.
* A device that stops reading no longer blocks every command: the connection
  is made anew.
* A reply with an error code but without a `result` is `Refused`.
* A source that refuses to list its search criteria, or never answers, no
  longer keeps the library from connecting, and one that was searchable stays
  so. Neither does a device that refuses to name the track that plays.
* Names come unescaped: `R&B`, not `R%26B`.
* `GetNowPlayingMedia` gives `Nothing` only when nothing plays; a reply that
  cannot be read is `Unreadable`.
* `newLogger` switches its handle to UTF-8, and a line that cannot be
  written no longer throws.
* The log no longer shows the account's login. A reply nobody waited for,
  which may hold it, is quoted in full only at `Debug`.

## 0.5.0.0 -- 2026-12-31

* Radio from TuneIn: `searchStations` finds stations, `playStation` plays
  one and waits until it sounds. No TuneIn account is needed.
* New type `Station`, and `toStation`, which makes one from a
  `SearchResult`.
* New `tuneInSource` and `stationCriteria`: where stations are searched,
  and how.
* `PlayStation` no longer takes the station's name: the device plays a
  station by its id alone.

## 0.4.0.0 -- 2026-12-29

* New operations for the playlists saved on the device:
  `saveQueueAsPlaylist`, `getPlaylists`, `deletePlaylist`.
* New type `Playlist`: its name, its id, and what to give `playAll`.
* `GetPlaylists` returns `[Playlist]` instead of `[SearchResult]`.
* New `playlistSource`: the source that holds the saved playlists.

## 0.3.0.0 -- 2026-12-29

* Durations are `NominalDiffTime` from the `time` package instead of the
  library's own `Seconds`, which is gone. A plain number is seconds:
  `fadeOut 30`, `commandTimeout = 5`.
* `toMicros` takes a `NominalDiffTime`.

## 0.2.0.0 -- 2026-12-28

`Heos.Operations` is smaller: one function for each thing a device can do.

* `play` and `playAll` wait until the music plays and return whether it
  started. `playItem x` is now `playAll [x]`; `untilPlaying` is gone.
* `search` takes the kind and the text, and finds the source itself:
  `search AlbumKind "Kind of Blue"`. It throws the new `NowhereToSearch`
  when no signed-in service can search. `whereToSearch` is gone.
* `queueNext` and `queueLast` replace `enqueue`.
* New `fadeOut`: fade the music out, stop it, put the volume back.
* New `getPlayMode` and `setPlayMode`: repeat and shuffle.
* No longer exported: `snapshot` (use the getters), `setPlayState` (`play`,
  `pause`, `stop`), `setPower` (`turnOn`, `turnOff`), `ensureOn` (playing
  does it itself), `searchable`.

Fewer modules: 9 instead of 28.

* The lower layers (connections, envelopes, URLs, discovery) are no longer
  modules of their own. `Heos.Internal` holds them all, with no promises.
* `Heos.Device` has only what connecting takes. `DeviceEnv` is abstract; the
  state behind it, `reconnecting` and `onAvr` are in `Heos.Internal`.
* `Heos` no longer re-exports the control line's commands, the rendering of
  commands and the reading of events.

Commands:

* New `GetPlaylists`: the playlists saved on the device.

## 0.1.0.0 -- 2026-12-23

* First version: discovery over SSDP, a supervised connection with
  heartbeats and reconnect, typed commands and events, a live view of the
  device's state, search, queue, playback, volume and power.
