# STEADY! — a co-op maze about not touching things

1–4 player cooperative online maze game in OCaml (`graphics` + Unix sockets +
`yojson`). Everyone steers a physics-smoothed cursor through their own maze
section; some corridors are gated until a teammate finishes. All players
reaching their goals = win. **Anyone** grazing a wall = everyone loses and a
player-uploaded prank video plays fullscreen on every client.

Design reference: `design_handoff_steady_maze_game/` (open the HTML in a
browser for annotated mockups). Project spec: `CLAUDE.md`.

## Build & test

```sh
dune build
dune test        # maze/physics/protocol unit tests + a full client/server e2e
```

Needs OCaml 5.x with `graphics`, `yojson` (and X11 at runtime). Optional at
runtime: `ffmpeg` (video frame extraction), `aplay`/`afplay`/`ffplay` (audio).
Without them the prank falls back to a built-in jumpscare + `assets/fallback_scream.wav`.

## Run

Solo, offline (build-order slice 1 — always works):

```sh
dune exec bin/client.exe -- --offline
```

Online (server on one machine, clients anywhere that can reach it):

```sh
dune exec bin/server.exe -- --port 7777
dune exec bin/client.exe -- --host <server-ip> --port 7777 --name AVA
dune exec bin/client.exe -- --host <server-ip> --port 7777 --name BEN
```

In the client: click **HOST MAZE** / **JOIN** on the title screen, claim a
character card in the lobby, optionally add a prank video under **PRANK
SETUP** (type a file path to an `mp4`/`webm` ≤ 20MB and press ENTER), ready
up, and the host starts the maze. `--smoke` draws every screen once and exits
(set `SMOKE_SHOTS=<dir>` to save screenshots; needs imagemagick).

## How it works

- **Deterministic maze**: the server sends only `seed + N`; every client
  regenerates an identical maze (splitmix64 PRNG, integer-only). Sections are
  carved per player by a recursive backtracker, wall tiles are merged into
  rounded-rect islands (visual = collision shape), and N−1 gates sit on
  solution paths with a chain dependency DAG — one random OPENER always has
  an ungated path.
- **Cursor physics** (the feature): the game cursor chases the OS mouse
  (`p += (m−p)·(1−exp(−14·dt))`, 1400 px/s cap, fixed 60Hz accumulator) and
  collision is tested against the swept physics cursor (r = 12px), not the
  raw pointer. 1.2s spawn grace + safe radius around the spawn pad.
- **Networking**: newline-delimited JSON over TCP (`TCP_NODELAY`),
  non-blocking `select`-style polling inside the single Graphics loop.
  Clients detect collision for their *own* cursor (zero lag); the server
  accepts the first LOSS report, validates FINISH server-side, opens gates,
  and freezes everyone (PAUSE) when a client goes silent > 600ms. Mid-game
  leavers: their gates auto-open and their section goes dormant.
- **Prank pipeline**: upload in the lobby (base64 64KB chunks, md5-verified),
  server fans out to all clients before the countdown; clients pre-bake with
  ffmpeg (640×360 PPM frames @15fps + wav) and blit frames ×2 on loss while
  shelling out for audio. Any missing piece degrades to the built-in
  jumpscare — the `Prank.play` boundary hides which one you got.

## Layout

```
bin/client.ml   window, render loop, input, net client, all screen flow
bin/server.ml   lobby, authoritative room, broadcast (select loop)
lib/maze.ml     generation: sections, gates, islands, BFS solvability
lib/physics.ml  cursor smoothing (pure, deterministic)
lib/collision.ml swept circle vs rounded-rect / gate / goal tests
lib/protocol.ml message types + JSON + base64 (shared)
lib/net.ml      non-blocking line-framed TCP
lib/game_state.ml screen state machine, timings, copy
lib/render.ml   all Graphics drawing (bitmap font, widgets, screens)
lib/prank.ml    upload chunks, ffmpeg pre-bake, fullscreen playback
lib/font.ml     5×7 bitmap font  ·  lib/theme.ml design tokens  ·  lib/rng.ml splitmix64
test/           unit tests + spawn-the-server e2e (plain asserts)
```

## Known prototype cuts

- No OS cursor hiding / window-leave pause (OCaml Graphics has no API for it).
- Rooms: HOST creates a room and gets a code; JOIN with the code enters it. Multiple rooms can run concurrently on one server.
- HARDER MAZE currently rerolls a new seed (no +20% path / −12px corridor yet).
- Remote cursors are drawn at the last synced position (no 100ms interpolation).
- Dead-end trimming / decoy-count tuning from the generator spec not implemented.
