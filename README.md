# heosd

A daemon for controlling Denon and Marantz receivers over the
[HEOS CLI protocol](https://web.archive.org/web/20240715054710/https://rn.dmglobal.com/usmodel/HEOS_CLI_ProtocolSpecification-Version-1.17.pdf),
written in Haskell. It exposes the receiver as an MCP server, so an AI agent
can turn it on, pick a source, set the volume and play music.

Runs on macOS (Apple silicon), Linux (x64, arm64) and Windows (x64, arm64).

## Features

- **Zero-config discovery**: finds HEOS devices on the local network over
  SSDP. No mDNS, avahi or other system services needed.
- **One long-lived connection**: keeps a single TCP session to the receiver,
  with heartbeats and automatic reconnect.
- **Typed commands**: every HEOS command is a Haskell value, rendered to the
  wire format with the protocol's escaping rules.
- **Events**: device notifications (volume, playback, source changes) are
  picked up as they happen and keep the daemon's view of the receiver current.
- **MCP server**: a small set of tools an agent can call without knowing
  anything about HEOS.

## Install

All it takes is Node 18 or newer. In Claude Code:

```sh
claude mcp add heos -- npx -y heos-mcp
```

In ChatGPT, the desktop app, [fill in this form](npm/heos-mcp/README.md#install),
or run one command and restart the app:

```sh
npx -y "@openai/codex" mcp add heos -- npx -y heos-mcp
```

In PowerShell on Windows the first word is `npx.cmd`:

```powershell
npx.cmd -y "@openai/codex" mcp add heos -- npx -y heos-mcp
```

[heos-mcp](https://www.npmjs.com/package/heos-mcp) brings a ready binary for each
of these systems. More on the clients and the settings is in
[its README](npm/heos-mcp/README.md). To build heosd yourself, read on.

To play from Tidal, Qobuz, Deezer or SoundCloud, first sign in to the service in
the HEOS app on the phone. Spotify and Amazon Music cannot be searched: HEOS does not allow it.
[More on music services](npm/heos-mcp/README.md#music-services).

## Layout

- [heos/](heos/): the library that speaks to the device. It knows nothing
  about MCP and can be used on its own.
- [heosd/](heosd/): the daemon and its MCP tools, built on the library.

## Building

Requires GHC 9.12 and cabal 3.14 or newer (both available via
[GHCup](https://www.haskell.org/ghcup/)).

```sh
cabal build all
cabal test all
```

## Running

There are two ways to connect an agent.

**The agent starts heosd itself** and talks to it over stdin and stdout:

```sh
claude mcp add heosd -- /path/to/heosd stdio
```

For a client with a JSON config:

```json
{ "mcpServers": { "heosd": { "command": "/path/to/heosd", "args": ["stdio"] } } }
```

**heosd runs all the time**, and any number of agents connect to it over HTTP:

```sh
heosd
claude mcp add --transport http heosd http://localhost:3000/mcp
```

## Settings

heosd works without any. To change something, create
`~/.config/heosd/config.yaml`, on Windows `%APPDATA%\heosd\config.yaml`; every
line in it is optional:

```yaml
device:
  playerName: Kitchen     # the player to control; set it if you have several
  address: 192.168.1.20   # skip the search and connect here
mcp:
  maxVolume: 30           # the agent cannot set it louder than this
  server:
    port: 3001            # for HTTP, when port 3000 is taken
logLevel: info            # debug, info, warn or error
```

`playerName` is the name shown in the HEOS app, in any letter case. If no
player has it, heosd cannot connect, and the agent only hears that the player
is not reachable. The reason is in the log, together with the right names:

```
No player named Kichen. Players here: Kitchen, Bedroom
```

The default music service is not set here: tell the agent which one it is, and
heosd remembers it.

heosd writes its log to stderr. When the agent started it, look in the
agent's own MCP log.

## License

[MIT](LICENSE)
