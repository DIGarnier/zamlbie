# zamlbie

## Overview
Zamlbie is a networked multiplayer TUI (Text-based User Interface) zombie infection game written in OCaml. Players can either fight to survive as humans or infect others as zombies in a multi-level themed game environment. The game leverages ATD for type definitions and a multicore [OxCaml](https://oxcaml.org) stack — Eio for structured concurrency, httpun for the RESTful API and httpun-ws for WebSocket connections — featuring dedicated server/client architecture.

![Demo of Zamlbie gameplay](img/demo.gif)

## Features
- **Multiplayer Gameplay**: Join existing games or create custom ones
- **Dual Roles**: Play as humans trying to survive or zombies attempting to infect
- **Multi-level Environment**: Navigate through multiple floors with various obstacles and strategies
- **Customizable Settings**: Configure game parameters like map size, view distances, and time limits
- **Scalable Architecture**: Designed to host hundreds of players simultaneously
- **Terminal-based Interface**: Clean, efficient TUI designed for accessibility and performance

## Technical Stack
- **Language**: [OxCaml](https://oxcaml.org) 5.4 (Jane Street's OCaml branch; multicore, effects-based concurrency)
- **Concurrency**: [Eio](https://github.com/ocaml-multicore/eio) with domains for parallelism
- **API**: REST + WebSockets ([httpun](https://github.com/anmonteiro/httpun) / [httpun-ws](vendor/httpun_ws/README.md) on the server, [cohttp-eio](https://github.com/mirage/ocaml-cohttp) + httpun-ws with [ocaml-tls](https://github.com/mirleft/ocaml-tls) on the client)
- **Messages**: JSON defined with ATD for the REST API, a small [binary protocol](#websocket-protocol) during games
- **Architecture**: Client-Server model

## Server Architecture

The server uses as few cores as its load needs, and can use all of them:

- **Every match has a home domain.** One *orchestrator* fiber exclusively owns the
  game's state, so there are no locks around game logic, and the connections of its
  players are served on the same domain. An update goes from the game to the socket
  without waking another core up.
- **Domains are filled one after the other** (`Domains`). Another one is started once
  those before it send 12,000 updates per second, and stops when it runs out of work.
  Every domain has to stop for each minor collection of any other, so idle ones would
  be a burden. `ZAMLBIE_DOMAINS` limits their number.
- **The first domain takes all connections.** It looks at the first line of the request
  without reading it, and hands the untouched socket over to the home of the match that
  the player wants to join.

A player can also join from another domain than the match's home, for example when a
proxy reuses a connection. All they exchange is messages:

- a per-match **inbox** (`Eio.Stream`) carries join and leave events (joins are
  answered through an `Eio.Promise`),
- a per-player **move mailbox** and **screen mailbox** (`Latest`) each hold a
  single value, the most recent one. Writing never blocks, so a slow client
  skips updates but can neither stall a match nor miss the end of the game.

The only shared mutable structures are the match registry (a mutex-guarded
table) and the atomic id generators.

### State machines

What can happen when is written down as types, and the code that decides is
separate from the code that does I/O:

| Module | States |
| ------ | ------ |
| `Lifecycle` | a match: `Lobby`, `Running`, `Over`. Pure and total: every event has a defined result in every state |
| `Match` | runs a `Lifecycle`: the only place where a match meets clocks and players |
| `Protocol` | a connection: `Joining`, then `Playing`. A GADT, so sending an update to someone who hasn't joined doesn't compile |
| `Ws.Frames` | a websocket's input: between messages, in a message, finished |
| `Rules` | settings that were validated; a game can't be created from anything else |

`Game`, `Level` and `Visibility` hold the game itself, without I/O either.

There are no `.mli` files. What a module hides, it hides in place:

- `open struct … end` for helpers,
- `include (struct … end : sig … end)` for types with something to protect:
  `private` if they are immutable, so that others can read but not forge them,
  and abstract if they hold mutable state.

### OxCaml

The project targets OxCaml `5.4.0+ox` and does not build on stock OCaml: the
terminal client uses OxCaml's patched `notty-community`, whose API differs
from upstream Notty (for instance, its `SIGWINCH` hook only accepts a
`portable` callback, so the compiler checks that the handler is safe to run on
any domain).

The compiler also checks that:

- only data that can't be raced on goes through a `Latest` mailbox (its type
  parameter must have the kind `value mod contended portable`),
- drawing what a player sees allocates nothing but the resulting message
  (`[@zero_alloc]` on `Game.draw`), and a view never goes further than the screen.

Eio and gluten are the ordinary upstream releases, with no mode
annotations: `Eio.Domain_manager.run` and `Eio.Stream` accept any value, so for
those the ownership rules above remain a convention. [httpun](vendor/httpun/README.md)
and [httpun-ws](vendor/httpun_ws/README.md) are vendored, with fixes.

### Websocket protocol
Every message is a byte telling what it is, followed by its content
(`lib/protocol.ml`). Client and server must be of the same version.

| From the server | |
|---|---|
| `J` id | joined, with this player id (decimal) |
| `R` text | rejected, with the reason |
| `U` floor cells | what the player sees: the floor, then 3 bytes per visible cell, its x and y relative to the player (signed) and its tile (`lib/view.ml`) |
| `GH`, `GZ` | game over, the humans or the zombies won |

The client sends `u`, `d`, `l` or `r` to move, and `q` to quit.

`test/test_fuzz.ml` checks that arbitrary bytes are either refused or are the only
encoding of a valid message.

## Installation
1. Install opam and create an OxCaml switch. OxCaml needs an x86_64 or arm64
   machine running macOS or a glibc-based Linux (not Alpine), or WSL 2 on Windows:
   ```bash
   # On Debian/Ubuntu
   apt-get install opam autoconf pkg-config libgmp-dev
   # On macOS
   brew install opam autoconf pkg-config gmp

   opam init
   opam update --all
   # Builds the compiler from source, so this takes a while
   opam switch create 5.4.0+ox --repos ox=git+https://github.com/oxcaml/opam-repository.git,default
   eval $(opam env --switch 5.4.0+ox)
   ```

2. Clone the repository:
   ```bash
   git clone https://github.com/yoangau/zamlbie.git
   cd zamlbie
   ```

3. Install dependencies:
   ```bash
   opam install . --deps-only
   ```

## Usage

### Running the server
```bash
dune exec server
```

### Running the client
```bash
# Join an existing game
dune exec client -- join <game_id>

# Create a new game with custom parameters
dune exec client -- create --width 30 --height 30 --human-view-radius 6

# For testing purposes, you can run multiple clients in separate terminals
dune exec server
./_build/default/bin/main_client.exe create --tick-delta 0.01 --max-player-count 2
./_build/default/bin/main_client.exe join <game_id>

# For testing in test mode
dune exec client -- test
```

### Game Controls
- Use arrow keys to move your character
- Press ESC or Ctrl-C to exit the game at any time

### Game Customization
You can customize various aspects of the game when creating a new session:

| Parameter                | Description                          | Default |
| ------------------------ | ------------------------------------ | ------- |
| `--width`                | Width of the game map                | 20      |
| `--height`               | Height of the game map               | 20      |
| `--human-view-radius`    | Vision radius for human players (the screen shows 10 cells) | 10      |
| `--zombie-view-radius`   | Vision radius for zombie players     | 8       |
| `--max-player-count`     | Maximum number of players            | 2       |
| `--time-limit`           | Game time limit in seconds           | 120     |
| `--tick-delta`           | Time between game updates in seconds | 0.5     |
| `--walls-per-floor`      | Number of walls on each floor        | 10      |
| `--staircases-per-floor` | Number of staircases between floors  | 2       |
| `--number-of-floor`      | Total number of floors in the game   | 3       |
| `--server-url` / `-u`    | Server URL for client connection     | http://127.0.0.1:7777 |

## Docker Deployment

### Building and Running with Docker

Run the published server image:
```bash
docker run -p 7777:7777 digarnier/zamlbie-server
```

Or build it yourself:
```bash
docker build -t zamlbie-server .
```

Run the server:
```bash
docker run -p 7777:7777 zamlbie-server
```

Run with custom port and interface:
```bash
docker run -p 8080:8080 \
  -e ZAMLBIE_SERVER_PORT=8080 \
  -e ZAMLBIE_SERVER_INTERFACE=0.0.0.0 \
  zamlbie-server
```

### Deploying to Render.com

1. Fork this repository
2. Create a new Web Service on [Render.com](https://render.com)
3. Connect your forked repository
4. Render will automatically detect the `Dockerfile` and `render.yaml`
5. Set environment variables (optional):
   - `ZAMLBIE_SERVER_INTERFACE`: Interface to bind to (default: `0.0.0.0`)
   - Render automatically sets `PORT` which the server will use

The server will be accessible at your Render URL (e.g., `https://zamlbie-server.onrender.com`)

### Environment Variables

The server supports the following environment variables:

| Variable | Description | Default |
| -------- | ----------- | ------- |
| `PORT` | Server port (used by Render.com and other platforms) | - |
| `ZAMLBIE_SERVER_PORT` | Server port (fallback if PORT not set) | 7777 |
| `ZAMLBIE_SERVER_INTERFACE` | Network interface to bind to | 0.0.0.0 |
| `ZAMLBIE_SERVER_URL` | Client: Server URL to connect to | http://127.0.0.1:7777 |
| `ZAMLBIE_DOMAINS` | The most cores to use | All |

Priority for port configuration: `PORT` > `ZAMLBIE_SERVER_PORT` > default (7777)

### Connecting to Remote Server

Connect your client to a remote server:
```bash
# Using command-line flag
dune exec client -- create --server-url https://your-server.onrender.com

# Using environment variable
export ZAMLBIE_SERVER_URL=https://your-server.onrender.com
dune exec client -- create
dune exec client -- join 123
```

## Game Rules
1. Humans must survive until the time limit expires
2. Zombies must infect all humans before time runs out
3. Players navigate through multiple floors using staircases
4. Limited vision requires strategic movement and cooperation

## Contributing
Contributions are welcome! Follow these steps to contribute:
1. Fork the repository
2. Create a new branch for your feature or bug fix
3. Submit a pull request with clear descriptions

## Authors
- Yoan Gauthier
- David Garnier

## License
This project is licensed under the MIT License. See the [LICENSE](LICENSE) file for details.
