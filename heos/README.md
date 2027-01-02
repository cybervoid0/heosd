# heos

A Haskell client for the HEOS CLI protocol, the network control protocol of
Denon and Marantz receivers, amplifiers and speakers.

- **Zero-config discovery**: finds HEOS devices on the local network over
  SSDP. No mDNS, avahi or other system services needed.
- **One long-lived connection**: keeps a single session to the device, with
  heartbeats and automatic reconnect.
- **Typed commands**: every HEOS command is a Haskell value, rendered to the
  wire format with the protocol's escaping rules.
- **Events**: device notifications (volume, playback, queue) are picked up as
  they happen and keep a live view of the device's state.
- **Power**: a second connection speaks the receiver's own control protocol,
  to turn it on and off.

## Example

Set the volume, find an album on the first music service somebody is signed in
to, and play it:

```haskell
{-# LANGUAGE LambdaCase, OverloadedRecordDot, OverloadedStrings #-}
import Control.Monad (filterM)
import Heos
import System.IO (stderr)

main :: IO ()
main = do
  logger <- newLogger stderr Warn
  -- Finds the device on the network, connects, and reconnects when the
  -- link drops. getDevice gives the current connection.
  withSupervised (defaultParams logger) $ \getDevice -> do
    device <- getDevice
    started <- runApp device $ do
      setVolume 15
      services <- getServices >>= filterM (isSignedIn . (.sid))
      found <- traverse (\service -> search service.sid AlbumKind "Kind of Blue") (take 1 services)
      case concat found of
        [] -> pure False
        album : _ -> playAll [album.target]
    putStrLn $ if started then "Playing" else "Nothing plays"
```

## What it can do

| Group | Actions |
| -- | -- |
| Playback | play, pause, stop, next and previous track, repeat and shuffle, what is playing now |
| Volume | read, set, raise and lower, mute |
| Search | list the music services, tell whether somebody is signed in, find an artist, album, track or playlist there |
| Queue | add next or last, list, jump to a track, remove tracks, clear |
| Radio | find a TuneIn station by name or genre, play it; no TuneIn account needed |
| Playlists | save the queue as a playlist on the device, list the saved ones, play, delete |
| Power | switch the receiver on or to standby |
| Everything else | any command of the protocol can be sent with `sendCommand` |

The first seven groups are ready-made actions in `Heos.Operations`. The rest of
the protocol, such as groups of players, favorites, inputs and quick selects,
is covered by the `Command` type: build a command and send it.

```haskell
import Heos

firstQuickSelect :: DeviceM ()
firstQuickSelect = onHeos $ do
  player <- getPlayerId
  sendCommand (PlayQuickSelect player (QuickSelectId 1))
```

The full list is in the
[documentation on Hackage](https://hackage.haskell.org/package/heos).

Start with the module `Heos`: it re-exports what an application needs.
Everything a device can be asked to do is in `Heos.Operations`. The lower
layers are in `Heos.Internal`, which may change in any version.

## Requirements

GHC 9.12.

## Status

Music was found and queued on Tidal, Qobuz, Deezer and SoundCloud. People
sign in to a service in the HEOS app: the protocol has no command for it. Spotify and Amazon Music
cannot be searched over the protocol.

Developed against a Marantz MODEL 60n. Other HEOS devices speak the same
protocol and should work; they are not tested.

Runs on Linux, macOS and Windows.

The commands follow version 1.17 of the
[HEOS CLI protocol specification](https://web.archive.org/web/20240715054710/https://rn.dmglobal.com/usmodel/HEOS_CLI_ProtocolSpecification-Version-1.17.pdf).

This is an unofficial library. HEOS, Denon and Marantz are trademarks of their
owners.

## Security

The HEOS protocol was made for a home network. It is plain TCP, with no
encryption and no way to check that the device is the one it claims to be.
The library follows the protocol and adds no protection of its own.

What this means for the account password:

* The library signs in only if you set `account`, and only when the device is
  signed out. The sign-in command carries the password as plain text, because
  the protocol has no other way to sign in.
* With `address = Nothing` the device is found by a search of the network, and
  the first one that answers is the one that receives the password.

At home, where every device on the network is yours, this is the intended use
and nothing to worry about. On a network you share with others, set `address`
to your device, or leave `account` empty and sign in once from the HEOS app:
the device remembers the account.

Without `account` the library sends no secret at all. The password is never
written to the log: `Credentials` shows it as hidden.

## License

[MIT](LICENSE)
