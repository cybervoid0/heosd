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

1. Open Settings → Plugins, the MCPs tab, and press Add → Add MCP server.
2. Fill in the form and leave the rest of it empty:

   | Field | What to enter |
   | --- | --- |
   | Name | `HEOS` |
   | Type | STDIO |
   | Command to launch | `npx` |
   | Arguments | `-y`, then press "Add argument" and enter `heos-mcp` |

3. Press Save, and Restart if the app offers it. Then ask in a new chat: "What is
   playing at home?"

In some versions of the app the form is under Settings → MCP servers → Add server.

Or skip the form: Codex shares its servers with the desktop app, so this command
does the same. Restart the app after it.

```sh
npx -y "@openai/codex" mcp add heos -- npx -y heos-mcp
```

In PowerShell on Windows write `npx.cmd` for the first `npx`.

ChatGPT in a browser does not see servers added this way.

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

Works on macOS 13 or newer (Apple silicon), Linux (x64, arm64), Windows 11 (x64,
arm64). Linux needs glibc 2.35 or newer: Ubuntu 22.04, Debian 12, Raspberry Pi OS
Bookworm 64-bit.

## Music services

First sign in to your music service in the HEOS app on the phone. The device
remembers the account, and the agent searches there. Your password never goes
through this server.

| Service | |
| --- | --- |
| Tidal, Qobuz | work |
| Deezer | works; its playlists cannot be searched |
| SoundCloud | works, tracks only |
| TuneIn radio | works, needs no account |
| Spotify, Amazon Music | no: HEOS does not let other programs search them |

With one service there is nothing to choose. With several, the agent asks once
which one is to be the default. Later just say it:

- "find Kind of Blue on Qobuz" searches there this one time
- "make Deezer the default" changes it from now on
- "which music services do I have?" lists them

Pause, volume, the sleep timer and the power do not depend on the service.

## What the agent can do

- find and play artists, albums, tracks and playlists of your music services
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
