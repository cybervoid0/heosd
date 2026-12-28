# Revision history for heos

## 0.2.0.0 -- unreleased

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
  does it itself). `searchable` moved to `Heos.Device.State`.

## 0.1.0.0 -- 2026-12-23

* First version: discovery over SSDP, a supervised connection with
  heartbeats and reconnect, typed commands and events, a live view of the
  device's state, search, queue, playback, volume and power.
