# Revision history for heos

## 0.5.0.0 -- unreleased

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
