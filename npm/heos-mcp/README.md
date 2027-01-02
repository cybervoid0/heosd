# heos-mcp

An MCP server that lets an AI agent play music at home on Denon and Marantz
devices with HEOS. "Play Kind of Blue", "a bit quieter", "turn it off in half
an hour" work in any MCP client.

Beta: developed and tested on a Marantz MODEL 60n. Other HEOS devices speak
the same protocol and should work. If yours does not, please
[open an issue](https://github.com/cybervoid0/heosd/issues).

## Install

Claude Code:

```sh
claude mcp add heos -- npx -y heos-mcp
```

ChatGPT, in the desktop app:

1. Open Settings → MCP servers → Add server.
2. Name it `heos`, choose STDIO, and enter the command `npx` with two arguments:
   `-y` and `heos-mcp`.
3. Save and press Restart. Then ask in a chat: "What is playing at home?"

ChatGPT in a browser does not see servers added this way. Codex shares them with
the desktop app, so this does the same:

```sh
codex mcp add heos -- npx -y heos-mcp
```

A client with a JSON config:

```json
{ "mcpServers": { "heos": { "command": "npx", "args": ["-y", "heos-mcp"] } } }
```

There is nothing to set up: the device is found on the local network. The
computer and the device must be on the same network.

macOS 15 or newer may ask whether your client can find devices on the local
network. Allow it, or the player will not be found. To change the answer later:
System Settings → Privacy & Security → Local Network.

If a firewall keeps the answers out and the player is not found, set its
`address` in the settings below.

A music service is used through the account you are signed in to in the HEOS
app. Tested with Tidal, and with TuneIn for radio. In another service the agent
may find music that it then cannot play: if so, please tell.

Works on macOS 13 or newer (Apple silicon), Linux (x64, arm64), Windows 11 (x64,
arm64). Linux needs glibc 2.35 or newer: Ubuntu 22.04, Debian 12, Raspberry Pi OS
Bookworm 64-bit.

## What the agent can do

- find and play artists, albums, tracks and playlists of your music service
- find and play radio stations
- tell what is playing, show and edit the queue
- pause, skip, repeat, shuffle
- change the volume, up to a ceiling you choose
- stop the music after some minutes, as a sleep timer (it runs only while
  your MCP client stays open and the computer does not go to sleep)
- save the queue as a playlist
- switch the device on and to standby

## Settings

All of them are optional. Create `~/.config/heosd/config.yaml`, on Windows
`%APPDATA%\heosd\config.yaml`:

```yaml
device:
  playerName: Kitchen     # the player to control, as named in the HEOS app
  address: 192.168.1.20   # skip the search and connect here
mcp:
  maxVolume: 30           # the agent cannot set it louder than this
  server:
    port: 3001            # for `heos-mcp http`, when port 3000 is taken
```

With more than one HEOS device at home, set `playerName`. Without it the server
takes one of them, and after a reconnect that may be another one.

If the agent says that the player is not reachable, look in the MCP log of
your client: it says why, and lists the names of the players it found.

`npx heos-mcp http` runs one server for several clients, on
`http://localhost:3000/mcp`. If it stops with "Address already in use", another
program has taken that port: set a different one in the config, as above.

## About

Written in Haskell; the source is at
[github.com/cybervoid0/heosd](https://github.com/cybervoid0/heosd). Since 0.1.1
GitHub builds the binaries from that source and publishes them itself; npm shows
the commit each version comes from. Unofficial:
HEOS, Denon and Marantz are trademarks of their owners.
