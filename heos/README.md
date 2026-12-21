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

Set the volume, find an album and play it:

```haskell
{-# LANGUAGE LambdaCase, OverloadedRecordDot, OverloadedStrings #-}
import Heos
import System.IO (stderr)

main :: IO ()
main = do
  logger <- newLogger stderr Warn
  -- Finds the device on the network, connects, and reconnects when the
  -- link drops. getDevice gives the current connection.
  withSupervised (defaultParams logger) $ \getDevice -> do
    device <- getDevice
    runApp device $ do
      setVolume 15
      whereToSearch AlbumKind >>= \case
        Nothing -> pure () -- no signed-in music service that can search
        Just (source, criterion) ->
          search source criterion "Kind of Blue" >>= \case
            [] -> pure ()
            found : _ -> enqueue AddReplaceAndPlay found.target
```

Start with the module `Heos`: it re-exports what an application needs. The
other modules are exposed for those who need the lower layers, and may change
between minor versions.

## Requirements

GHC 9.12.

## Status

Developed against a Marantz MODEL 60n. Other HEOS devices speak the same
protocol and should work; they are not tested.

This is an unofficial library. HEOS, Denon and Marantz are trademarks of their
owners.

## License

[MIT](LICENSE)
