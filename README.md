# zamlbie

## Overview
Zamlbie is a networked multiplayer zombie infection game written in OCaml, for terminals and browsers. Humans repair generators to open the way out of a multi-level building, while zombies hunt them down. The game leverages ATD for type definitions and a multicore [OxCaml](https://oxcaml.org) stack — Eio for structured concurrency, httpun for the RESTful API and httpun-ws for WebSocket connections — featuring dedicated server/client architecture.

![Zombies run after a human, under the bloody sign of the game](web/art/title-wide.webp)

Play it now, in a browser: <https://digarnier.github.io/zamlbie/>

## Features
- **Multiplayer Gameplay**: Join whoever waits, or create a game of your own for up to 12
- **Dual Roles**: Play as humans trying to get out or zombies attempting to infect them
- **Multi-level Environment**: Navigate through multiple floors with various obstacles and strategies
- **Customizable Settings**: Configure game parameters like map size, view distances, and time limits
- **Scalable Architecture**: Designed to host hundreds of players simultaneously
- **In a browser**: The server gives a page to play on computers and phones, together with those who are in a terminal
- **2.5D in the terminal**: An underground lab, spotless at first, that falls apart as time runs out, drawn with quarter blocks. Needs a terminal with 24-bit colours; 80×24 shows everything with the default settings

## Technical Stack
- **Language**: [OxCaml](https://oxcaml.org) 5.4 (Jane Street's OCaml branch; multicore, effects-based concurrency)
- **Concurrency**: [Eio](https://github.com/ocaml-multicore/eio) with domains for parallelism
- **Browsers**: [js_of_ocaml](https://github.com/ocsigen/js_of_ocaml) and WebGL 2
- **API**: REST + WebSockets ([httpun](https://github.com/anmonteiro/httpun) / [httpun-ws](vendor/httpun_ws/README.md) on the server, [cohttp-eio](https://github.com/mirage/ocaml-cohttp) + httpun-ws with [ocaml-tls](https://github.com/mirleft/ocaml-tls) on the client)
- **Messages**: JSON defined with ATD for the REST API, a small [binary protocol](#websocket-protocol) during games
- **Architecture**: Client-Server model

## Client Rendering

What does no input or output is in `lib/core`, a library of its own: the game, its protocol
and how it looks are the same for the server, terminals and browsers. The client draws what the server sends, and what it remembers:

- `Scene` holds what there is around the player, where everyone came from, and the places
  that were seen before in this game. Each update makes the next scene from the one before,
  in the order they came. Characters and their tracks are never remembered.
- `News` compares two scenes to tell what just happened: who the player is when the game
  starts, that they were caught, that the exits are open.
- `Tile` paints a cell, and `Person` someone. What is made of many cells is drawn as one
  thing: walls join, panes share a frame, and racks touch. Walls are dark and the floor is
  light, for rooms to read like a floor plan even where the light is poor. The edge of a wall
  catches the light above its front, which is darker and throws a shadow: it stands on the
  floor, however small it is. Glass is a bright blue pane in it.
- `Picture` puts them together and lights them, for terminals. A wall is drawn low when the
  player sees what is behind it, so nothing that was sent is ever hidden. People are partly
  transparent in front of things that matter, such as generators, but only on stairs, not in
  front of them: it has to be clear whether one is on the steps. Remembered
  places are dim and colder: they may have changed since. `Lighting` and `Decor` tell how
  bright and how stained each place is, and `Glow` reddens the edges of the screen.
  `test/test_picture.ml` checks that, whatever the tiles.
- `Display` is what the terminal shows. A character has four pixels but two colours, so
  the closest are mixed. `Writer` only sends the characters that changed, and the
  colours that the terminal doesn't already use. `test/test_display.ml` feeds that to a small
  terminal, which must show the same.

It draws up to 30 times per second, so that is made to be cheap. A frame of 150 by 46
characters takes about 2 ms, and what it allocates is gone right after:

| Type | How it is kept |
| ---- | -------------- |
| `Color.t`, `Display.Character.t` | a whole number (kind `immediate`): to compare two characters with their colours is to compare two integers |
| `Light.t` | three floats in registers (`float# & float# & float#`), never on the heap |
| `Canvas.t`, `Lighting.t`, `Decor.t` | arrays of 32-bit floats, side by side |
| `Cells.t`, `Picture.t`, `Display.t` | used again for each frame, and only grow when the terminal does |

Modules hide all this: their signatures only show kinds, that a function allocates nothing
(`[@@zero_alloc]`), and that it keeps nothing of what it is given (`@ local`).

The client is never told where on the map it is. An update says how far the player went
since the last one they got: nowhere if they walked into a wall, and further than a cell if
the server skipped updates because the connection was slow. That makes the ground scroll,
and tells how remembered places are now placed around the player.
Nor is it told who is who: other characters glide from a cell where there was someone.

### In a browser

A page can draw 60 times per second or more, but JavaScript is too slow to light all the
pixels each time. So the client in [web/](web) only paints a cell when it changes, in a
`Sheet` that the graphics card keeps. For each frame, `Stage` says where the cells and
people are, and small programs in `Shaders` do the rest for each pixel: the light, what
fades into the dark, and what is remembered.

- `Motion` makes people walk at an even speed, from wherever they are on the screen. `Pace`
  measures how regularly updates come, so that nobody has to stop before the next one.
- The player leans towards where they are about to go at once, before the server knows.
- `Quality` draws fewer pixels if the graphics card is too slow for all of them.

All that is written is on strips of label tape: no panels, no borders, and as few words as
can be. `News.labels` and `News.plan` say what is on them, and their tone gives the colour.
The letters are drawn as dots in `web/font/glyphs.txt`. After a change there,
`python3 web/font/make.py` puts the font in the page again.

`Backdrop` shows the scenes behind the menu and at the end of a game: a still picture at
first, then the same one moving, unless the player prefers less motion. The programs in
`web/art/make` draw them all, body by body, wide for computers and tall for phones. After a
change there, `python3 web/art/make/scenes.py` makes them again. It needs numpy and Pillow. The zombie in the
tabs of browsers is drawn dot by dot in `favicon.py`.

`Device` stops browsers from treating the game as a page: nothing zooms, no menu opens under
a thumb, the screen of a phone stays on during a game, and going back leads to the menu, not
out of the site. `web/manifest.json` lets phones put it with their other games, without the
bars of the browser.

A frame takes less than a millisecond of JavaScript. `test/test_browser.ml` checks that
people walk evenly even if updates don't come so, and `web/test` that a game is exactly the
same once compiled to JavaScript.

## Server Architecture

One domain is specialised in connections, the others in games:

| Module | Where | What it does |
| ------ | ----- | ------------ |
| `Front` | its own domain | Takes all connections, answers `/create_game` and `/lobbies`, and passes players on to the worker of their match. Never runs a match |
| `Scheduler` | in the front | Decides which worker runs which game, and when workers start and stop. No I/O: events in, actions out |
| `Worker` | one domain each | Runs matches and the connections of their players. Knows nothing of the other workers |

- **A match and its players share a domain**, so an update goes from the game to the
  socket without waking another core up, and there are no locks around game logic.
- **There are as few workers as the load needs.** Games go to the first one that sends
  less than 20,000 updates per second and keeps up with its ticks. Another one is started
  when there is none, and stopped after 10 seconds without a match, as every domain has to
  stop for each minor collection of any other. `ZAMLBIE_DOMAINS` limits their number; the
  front comes on top, as it has too little to do to deserve a core of its own.
- **Sockets change hands.** The front looks at the first line of a request without taking
  it, then gives the untouched connection to the worker. That is why a connection
  serves only one request.

Domains share nothing: they only send each other messages, through a `Mailbox`.

An update takes one of two ways from the tick to the player:

- **Straight to the socket**, when nothing else is waiting to be sent. The view is drawn
  in the one buffer of the worker, gets its headers in place, and is sent from there
  without waiting (`Ws.Frames.send_now`). No fiber wakes up and nothing is allocated.
- **Through a `Latest`**, when the client is slow. It only keeps the most recent view, so
  a slow client can neither stall a match, nor fill the memory, nor miss the end of the
  game. If the system took only a part of a message, the rest goes this way too.

### State machines

What can happen when is written down as types, and the code that decides is
separate from the code that does I/O:

| Module | States |
| ------ | ------ |
| `Lifecycle` | a match: `Lobby`, then `Running`, then a lobby again for the next game. A GADT, as are the transitions between the two: ticking a lobby or joining a running game don't compile |
| `Match` | runs a `Lifecycle`: the only place where a match meets clocks and players |
| `Scheduler` | a worker: `Stopped`, `Running`, `Stopping`. Its events are a GADT, so that each has an answer of its own type: a worker or a refusal for a player who joins, a list for the lobbies |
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

- domains only exchange data that can't be raced on (what goes through a `Mailbox` must
  have the kind `value mod contended portable`),
- a connection that was handed over is never used again by the front, nor used twice by
  a worker (`Socket.t` is `unique`),
- the scheduler touches nothing that is shared (`Scheduler.handle` is `portable`), and
  choosing a worker allocates nothing,
- drawing what a player sees and sending it allocates nothing (`[@zero_alloc]` on
  `Game.draw` and `Ws.Frames.send_now`), and a view never goes further than the screen.

Eio and gluten are the ordinary upstream releases, with no mode
annotations: `Eio.Domain_manager.run` accepts any function, so that a worker captures
nothing but mailboxes when it starts (`Front.start_worker`) remains a convention. [httpun](vendor/httpun/README.md)
and [httpun-ws](vendor/httpun_ws/README.md) are vendored, with fixes.

### Websocket protocol
Every message is a byte telling what it is, followed by its content
(`lib/core/protocol.ml`). Client and server must be of the same version.

| From the server | |
|---|---|
| `J` id | joined, with this player id (decimal) |
| `R` text | rejected, with the reason: the game started or ended while the player was connecting. Those who come later get an HTTP error, 409 or 404, instead of a websocket |
| `U` view | what the player sees and knows, [packed](#views) in about 30 bytes |
| `W` waiting | what the first game waits for, in 9 bytes: whether the player is ready (`R` or `-`), then 4 numbers of 16 bits: how many are there, for how many seats, how many are ready, and in how many seconds the game starts (65535 if it waits for someone). Sent again when any of it changes. A `U` means that it has started |
| `G` standing | game over: what became of the player (`E`scaped, `I`nfected, `L`eft behind, or first `Z`ombie), then 8 numbers of 16 bits: how many escaped, were infected, were left behind and were zombies from the start, how many humans the player caught, the games played, their points, and the most points anyone has. Then what the next game waits for, as in `W` |

The client sends `u`, `d`, `l` or `r` to move, `b` to pull a breaker, drop a
shelf or lunge, `w` and a number to say how the panel in front of them is now, `p` to
play as soon as others want to and `q` to quit.

#### Views
They are sent to every player twice a second, so they are packed in bits, without regard for
bytes (`lib/core/bits.ml`). Many are small numbers, which take a bit for 0, 3 up to 2, 5 up
to 6, and so on. Only `lib/core/view.ml` knows the format, and describes it once for both
writing and reading. In order:

- The floor, and how far the player went since their last update: nowhere, by a cell, or by
  two numbers of 16 bits. In the first update of a game, it is their place in the pattern of
  lights and stains, and the seed of the game.
- What players know besides what they see: whether they play or watch, the generators to
  repair, how close danger is, the seconds left, how many humans they caught, in how many
  seconds the daylight gets them out, whether they have a flare to throw and if it comes first, which way noise and a scent come from, how far the
  staircase to take is, for a lost zombie, and the breaker or panel in front of them. Most
  take a bit when there is nothing to tell.
- The 21 by 21 cells around the player, row by row. Each is guessed from the one before it
  and two of those above, as walls and what is hidden have straight edges. All there is to
  say is how many guesses in a row are good, then what comes instead, and so on.
- The players in sight, each with a cell, and whether zombies are blind. They hide nothing.

A view is complete, so a client that is late can miss some. As it must never be told where
things are, everything is relative to the player: danger is only a number from 0 to 3, noise
is in one of 8 directions, sometimes by a staircase, and a scent is one of 6. Only that
staircase has a place.

`test/test_fuzz.ml` checks that arbitrary bytes are either refused or are the only
encoding of a valid message, and has a second and plain description of views.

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
# See the games that wait for players on the public server
dune exec client -- list

# Join an existing game
dune exec client -- join <game_id>

# Create a new game with custom parameters
dune exec client -- create --width 30 --height 30 --human-view-radius 6

# On a server of your own. For testing purposes, you can run multiple clients in separate
# terminals
dune exec server
./_build/default/bin/main_client.exe create --local --tick-delta 0.01 --max-player-count 2
./_build/default/bin/main_client.exe join --local <game_id>

# To practise alone, without zombies nor a server
dune exec client -- test
```

### In a browser
Open <https://digarnier.github.io/zamlbie/>, or the address of a server of your own, such as
<http://localhost:7777>. *Play*
joins those who wait for others, or opens a game for them to come. Whoever waits gets a link
to send to friends. *How to play* is a short lesson, which starts by itself the first time.
On a phone, drag a finger anywhere to walk. *Add to Home Screen*, in the menu of the browser,
makes it fill the screen.

The server only has the page if it was built where js_of_ocaml is installed:
```bash
opam install js_of_ocaml js_of_ocaml-ppx
```

### Game Controls
- Use arrow keys to move your character, or WASD in a browser
- Press SPACE to open the panel in front of you, or drop the shelf next to you, behind you if
  you are clever. When there is neither, it throws your flare onto the generator or the open
  exit you see nearby, which also comes before the panel when a zombie is in sight. As a zombie,
  press it to lunge
- Press ENTER to start without waiting for a full game, and after a game to play again
- Press ESC or Ctrl-C to exit the game at any time

### Game Customization
You can customize various aspects of the game when creating a new session:

| Parameter                | Description                          | Default |
| ------------------------ | ------------------------------------ | ------- |
| `--width`                | Width of the game map, at least 8    | 20      |
| `--height`               | Height of the game map, at least 8   | 20      |
| `--human-view-radius`    | Vision radius for human players (the screen shows 10 cells) | 10      |
| `--zombie-view-radius`   | Vision radius for zombie players     | 8       |
| `--max-player-count`     | Number of players, at least 2 online | 2       |
| `--time-limit`           | Game time limit in seconds           | 300     |
| `--tick-delta`           | Time between game updates in seconds | 0.5     |
| `--map`                  | What floors look like: `rooms`, `maze`, `cave`, `warehouse`, `open`, or `mixed` for a different one of the first four on each | mixed   |
| `--repair` / `-r`        | How generators are [repaired](#repairs): `wires` or `breakers`          | wires    |
| `--staircases-per-floor` | Number of staircases between floors  | 2       |
| `--number-of-floor`      | Total number of floors in the game   | 3       |
| `--server-url` / `-u`    | Server to play on                    | The public one, see [below](#moving-the-server) |
| `--local` / `-l`         | Play on a server of this machine     |         |

## Docker Deployment

### Building and Running with Docker

```bash
docker build -t zamlbie-server .
docker run -p 7777:7777 zamlbie-server
docker build --target test .   # runs all the tests
```

The [Dockerfile](Dockerfile) starts from [`digarnier/oxcaml-dev`](oxcaml-dev/README.md),
which has OxCaml and the libraries already compiled, so that this takes a minute or two after
the first download (1.8 GB).

Run with custom port and interface:
```bash
docker run -p 8080:8080 \
  -e ZAMLBIE_SERVER_PORT=8080 \
  -e ZAMLBIE_SERVER_INTERFACE=0.0.0.0 \
  zamlbie-server
```

### Continuous integration and deployment

[GitHub Actions](.github/workflows/ci.yml) runs all the tests for every push. It also builds
the image of the server, and [tries it](.github/smoke-test.sh) with as little CPU and memory
as Render's free plan has: someone joins a game, and a browser opens the page.

[Render](https://render.com) then builds and runs what reaches `main` and passes. Its
service has *Auto-Deploy* set to *After CI Checks Pass*. Its settings are in
[render.yaml](render.yaml), which Render only reads for services that a
[Blueprint](https://render.com/docs/infrastructure-as-code) manages.

The page for browsers is also on [GitHub Pages](https://digarnier.github.io/zamlbie/), so that
it opens at once even if the server sleeps. The same workflow publishes it. It finds the
server with [servers.json](servers.json), and tells players when one of the two is newer than
the other. To put it anywhere else, copy the files of:
```bash
docker build --target page --output site .
```

A deployment ends the games in progress, about a minute after the new version is up.
Changes to the documentation alone don't cause one.

### Moving the server

Clients find the public server by reading [servers.json](servers.json) from `main`: to move
it, change the address there. GitHub takes about 5 minutes to show the new one to everybody.

- Only the first server of the list is used for now.
- `protocol` must be the same as `Protocol.version`, which changes when older clients can't
  play with the server anymore. They then ask the player to update.
- A client that can't read the list uses the last one it got, then the address it was built
  with (`Config.default_server_url`).

### Environment Variables

The server supports the following environment variables:

| Variable | Description | Default |
| -------- | ----------- | ------- |
| `PORT` | Server port (used by Render.com and other platforms) | - |
| `ZAMLBIE_SERVER_PORT` | Server port (fallback if PORT not set) | 7777 |
| `ZAMLBIE_SERVER_INTERFACE` | Network interface to bind to | 0.0.0.0 |
| `ZAMLBIE_SERVER_URL` | Client: Server URL to connect to | The public server |
| `ZAMLBIE_SERVER_LIST` | Client: where to read the list of servers | `servers.json` on GitHub |
| `ZAMLBIE_DOMAINS` | The most domains to run games on | One per core, or as many as the CPU limit of the container is worth, rounded up |

Priority for port configuration: `PORT` > `ZAMLBIE_SERVER_PORT` > default (7777)

### Logs

The server writes a line when a game is created, when a player joins or leaves (and why),
when a round starts, and how it ended. While games run, it also tells every 5 minutes how
many there are, how late their ticks were, and how much memory is used. On Render, they are
in the *Logs* of the service, for 7 days on the free plan. Games and players are only numbers
in there, which start over with the server.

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
![The same room at the start, later on, and once the exits are open: generator, shelves, stairs, a zombie coming](img/objectives.png)

Everyone wins or loses for themselves: humans must get out, and the zombie that starts the
game must not let them. There are two of them from 6 players on.

1. Two **generators** must be repaired to open the exits, three from 3 players on, and four
   from 8 on. There are more in the building, for zombies not to be able to guard them
   all: 2 more, 3 from 3 players on, and 6 from 6 on
2. Humans **repair** a generator from next to it. It works once its lamps are all lit, and
   those that are stay so. How they light them is chosen when the game is created, see
   [below](#repairs)
3. The 4 **exits** are at the edges of the ground floor. Once they are open, a human who walks
   into one is out, and watches the others. **Daylight** comes in, 2 steps far, then a
   step further every 10 seconds, up to 4: humans are safe in it, and zombies can't go
   there. They can't just wait in front of the exits. Those it reaches walk out of it.
   Nor can humans stay there: after 5 seconds in the light, in all, they count as out.
   The last line of the screen counts down
4. **Time runs against humans**: those who are still inside at the end have lost
5. A human who ends up on the same cell as a zombie is **infected**, and becomes one. So is
   one who swaps places with a zombie: there is no slipping past
6. Humans can drop each **shelf** once, when they are on it or next to it. It blocks the way
   for zombies, but not for humans, who climb over. A zombie next to it breaks it in 4
   seconds, and several do it faster
7. Zombies can **lunge**: two cells at once, the way they are going, which also catches who
   is on the first. They must rest for 5 seconds before they can again, and so must those
   who have just been infected. It catches who runs straight ahead, not who steps aside, and
   it stops at a barricade
8. Zombies **hear** repairs within 7 cells on their floor, and breakers being pulled from
   anywhere on it. All of them hear a generator that starts to work, a panel that is left half
   done, or a wrong breaker. An arrow tells them which way
9. Zombies see the **tracks** of humans, for 3 seconds: red feet on the floor, brighter as
   they are fresh. Humans don't see them
10. Humans feel their **heart** beat when a zombie is near on their floor, even behind a wall:
    the edges of the screen turn red at each beat, faster as it is closer. It doesn't tell
    where the zombie is
11. **Lost** zombies smell the nearest human: after 15 seconds without noise or anyone close,
    and as often as long as that lasts, red smoke drifts in from the edge of the screen for 2
    seconds. It comes from one of six arcs, so it only tells roughly where to look, and the last line says
    if it is upstairs or downstairs. The arc is then towards the staircase, which a sign shows
    for as long as they are lost, even where they have never been, if it is within 10 cells.
    Once the exits are open it takes only 6 seconds, for zombies to hunt rather than guard
12. Each human has one **flare**, to drive away the zombies who guard a generator, or an exit
    once they are open. It can only be thrown onto one of those, from where they see it. The
    floor blinks orange for 3 seconds, as far as 5 cells around it but not behind walls, then
    the flare shines for 10 seconds. Zombies who are still there are **blind** for 20 seconds,
    in which they can't infect anyone. For the first 5 they run away from it, wherever the
    player wants to go. Then the player leads them again, and sees a little further each
    time, but can't go back to where it shone. Those who ran out in time see well, and are
    only kept out while it shines

![A human throws a flare onto a guarded generator, the floor blinks, then it shines](img/flare.png)

Nobody tells humans where to go: looking for generators and exits is their game, with what
they remember of the lab. An exit that is shut has a red frame, and a green one once it is open.
Zombies have to find the exits themselves too, but they are told which way noise comes from: the
arrow is the start of the shortest way to walk there, and says so when it goes by a staircase.

Staircases can be entered from every side, and take those who walk onto them. They arrive on
the one that goes back, which does nothing to who stands there: to take it, they walk off and
onto it again.

Places that were seen stay on the screen, in the dark. What is there may have changed.

![A human among the places they remember, and a zombie among the tracks of humans](img/memory.png)

The lab is clean and lit at the start. As time runs out its neon tubes flicker and die, and
blood and dirt spread. More tubes flicker when a zombie is near, and red alarm lights turn once
the exits are open. The server only sends what each cell is: clients decorate them, always the
same way for a given place. The seed of the game, which it sends once, makes each game differ.
Lights and stains repeat every 12 by 10 cells, and players only get where they start modulo
that, after a secret shift, the same for all. So everyone sees the same stains, but a player
can't tell where they are on the map. Two who compare only learn how far apart they are modulo
12 and 10.

What happens is announced at the top: who you are, that a generator works, that you caught
someone.

How many generators there are is in `Rules`. Simulated players chose the number, when a repair
took 8 seconds and humans were told the way, some with zombies that wait near the exits: when humans hesitate a quarter of
the time they see a zombie, about a third of them escape. It is a quarter with 8 to 12
players, and two fifths with 2 or 3.

Others showed later that zombies who only guard generators won nearly always in large games:
one human in seven got out with 8 to 12 players. With flares and more generators to choose
from, it is about half, and two in five when zombies hunt. These players know where
everything is and waste no flare, so people get out less often.

### Repairs
There are two ways, to try them out:

- `wires`: two opposite sides of the generator have a panel. Its nine tiles turn when
  they are pressed, and the current that comes in on the left must light them all. Whoever starts one has to finish
  it: if they run away, are caught or quit, and nobody else is there, another panel takes its
  place and all zombies hear the generator for 3 seconds. Looking is free, and so is undoing
  what was done
- `breakers`: there is one on each side of the generator that can be reached. The space bar
  pulls the one where the player stands. It is heavy: it flips after 2 seconds, with those
  around its corners, or springs back if they leave. Players have to remember that rule: only
  the lamps are shown. There is a single set of breakers to
  flip, three or more of four, and all zombies hear the ones that aren't in it. Two humans
  can each pull their own

The space bar opens a panel. The arrows then move in it, and the space bar presses. Holding
it gets out, which undoes what it pressed on its way down, and so does `esc`. The panel
closes when it is solved. The game goes on around it all the while.

Panels are all the same for the server, the protocol and what draws them. A new puzzle is a
module of type `Puzzle.S` (`lib/core/puzzle.ml`), such as `Wiring`, a line in the list of
`Panel`, and its name in `game.atd` and `Repair`.

### Starting

A game starts when it is full. From two players on, anyone can ask to start now: it does 10
seconds later, for others to have a chance to come, or at once if they all ask.

### Playing again

After a game everyone stays together, and those who left can come back, or others, with the
same `join` command. The next game starts when everyone has pressed ENTER, or 20 seconds
after two players have. It is on a new map, and others start as zombies: everyone gets
their turn.

Zombies win if nobody gets out, those who were infected too. Escaping is worth two points, and
each human caught one, for anyone. Points add up from game to game, and players read what they
got theirs for.

### Maps

`Building` makes them, in steps:

1. Each floor gets a rough layout: *rooms*, a *maze*, a *cave* or a *warehouse*. Each floor
   of a mixed map has a different one.
2. Doors are opened until every place can be reached. Nobody is ever locked in.
3. Staircases, exits and generators are added far from each other, above all exits from other
   exits and generators from other generators, and doors where they are in the way.
4. More doors are opened, so that no wall takes more than 14 steps to walk around. This makes
   loops to escape through, though there are still dead ends to avoid.
5. Doors are opened again, so that zombies never have to go through the light of the exits.
6. Windows are added, which let players see each other through walls that they must walk
   around. They are up to 4 cells long: many small ones would make a maze hard to read.
7. Shelves are put in doorways, one for 35 cells, where they block a way once dropped.

`test/test_core.ml` checks all of this on thousands of random maps.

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
