# CLAUDE.md — Chill Maze Game

## What this project is

A variable-player (1–4) cooperative online maze game in **OCaml**, inspired by the classic "Scary Maze Game" prank. Players guide a cursor through a procedurally generated maze using smoothed custom mouse physics. Everyone wins when all players reach their personal goals. If **anyone** touches a wall, **everyone** loses and a full-screen prank video (uploaded by a player before the match) plays.

This is a one-day class project. Prioritize a working demo over polish. When in doubt, choose the simplest implementation that works.

## Tech stack (do not deviate without asking)

- **Language:** OCaml (5.x), built with **dune**
- **Rendering:** OCaml `graphics` library (the classic Graphics module). Desktop windowed app — NOT a browser app.
- **Networking:** TCP sockets via `lwt` + `lwt.unix` (or plain `Unix` sockets with `select` if Lwt integration with the Graphics poll loop gets hairy)
- **Serialization:** simple line-delimited JSON via `yojson` (keep the wire protocol human-readable for debugging)
- **Video playback:** OCaml Graphics cannot decode video. Pre-extract frames with `ffmpeg` (shell out) into a directory of images, blit them in a loop, and shell out to `ffplay -nodisp` / `afplay` / `aplay` for audio. A/V sync only needs to be approximate.
- **Testing:** `alcotest` for pure logic (maze gen, physics, dependency graph)

## Repo layout

```
/bin
  client.ml        — entry point: window, render loop, input, net client
  server.ml        — entry point: lobby, authoritative game state, broadcast
/lib
  maze.ml          — generation, sections, gates, solvability
  physics.ml       — cursor smoothing/inertia model (pure, deterministic)
  collision.ml     — wall/gate/goal tests against physics cursor
  protocol.ml      — message types + JSON encode/decode (shared client/server)
  game_state.ml    — state machine: Lobby | Playing | Won | Lost
  render.ml        — all Graphics drawing code
  prank.ml         — video upload/download, frame extraction, playback
/test
  test_maze.ml, test_physics.ml, test_protocol.ml
/assets
  fallback.png, fallback_scream.wav   — default prank if no upload
```

## Core gameplay rules (authoritative spec)

1. **Lobby:** server waits for 1–4 clients; host presses start. N = number of connected players.
2. **Maze:** one shared maze split into N sections. Each player has a spawn and a personal goal in their own section.
3. **Gates:** some corridors are gated. A gate opens when a specific other player reaches their goal. The dependency graph must be a DAG (no deadlocks) and at least one player must always have an ungated path. N=1 → no gates.
4. **Win:** all N players reach their goals.
5. **Loss:** ANY player's cursor touches a wall at any moment → instant loss for everyone → prank video plays full-screen on ALL clients → return to lobby.
6. **Prank upload:** before the match, any player can upload a short video file (< 20 MB) to the server; the server distributes it to all clients, which pre-extract frames. If no upload, use `/assets` fallback image + sound.

## Mouse physics (this is a feature, not a bug)

Do NOT use the raw OS cursor position for collision. Implement a game cursor that chases the mouse:

- Model: `velocity += k * (mouse_pos - cursor_pos) * dt; velocity *= damping; cursor_pos += velocity * dt`
- Tune `k` and `damping` so it feels smooth but responsive (start: k=25.0, damping=0.85, 60 fps fixed timestep).
- Physics must be **pure and deterministic** (fixed timestep, no wall-clock in the math) so the server can replicate it for authoritative collision.
- Collision is tested against the **physics cursor**, drawn as a visible dot (~6 px radius).

## Networking architecture

- **Server-authoritative.** Clients send raw mouse positions at ~30–60 Hz; the server runs the same deterministic physics + collision for every player and broadcasts: all cursor positions, gate states, per-player finished flags, and win/loss events.
- Wire protocol (line-delimited JSON), messages at minimum:
  - client→server: `join {name}`, `start`, `mouse {x, y}`, `upload_video {bytes_b64}` (chunked)
  - server→client: `lobby {players}`, `game_start {seed, n, assignments}`, `state {cursors, gates, finished}`, `game_over {result: win|loss}`, `video {bytes_b64}` (chunked)
- Maze is never sent — only the RNG **seed** + player count; both sides generate identically.
- Handle disconnects: mid-game disconnect = treat that player's section as finished (or end the round; pick one and document it).
- For the demo, the server runs on one machine with a reachable IP/port; no NAT traversal, no TLS, one session at a time.

## Maze generation

- Grid-based recursive backtracker (randomized DFS) per section, sections tiled side by side, connected by gated corridors.
- Corridors must be wide enough for the cursor dot + physics overshoot (start: cell size 40 px, corridor ~28 px).
- After generation, verify with BFS: every spawn→goal path exists assuming gates open in dependency order. If verification fails, regenerate with a new seed (bounded retries, then loosen constraints).
- Same seed + same N ⇒ identical maze on all machines. Write a test for this.

## Build order (do these as vertical slices, in order)

1. **Single-player offline slice:** window, maze gen + render, mouse physics, wall collision → fallback image+sound prank. *This alone is a demoable game.*
2. **Networking slice:** server + 2 clients on localhost, synced cursors, server-authoritative loss.
3. **Co-op slice:** N sections, personal goals, gates + dependency DAG, all-finish win.
4. **Prank upload slice:** video upload, distribution, ffmpeg frame extraction, full-screen playback.
5. **Polish:** lobby UI text, countdown, rematch, tuning.

Never break slice 1 while building later slices. Keep `--offline` flag on the client so slice 1 is always runnable.

## Conventions & constraints

- OCaml Graphics is single-threaded: structure the client as one loop — poll input → drain network messages (non-blocking) → step physics → draw. No blocking reads in the render loop.
- All game logic in `/lib` must be pure/testable; `/bin` files are thin wiring.
- No opam packages beyond: `graphics`, `lwt`, `yojson`, `alcotest`. Ask before adding others.
- Run `dune build` and `dune test` after every change; do not leave the tree broken.
- Commit after each working slice with a message naming the slice.
- If a slice is at risk, apply the documented fallbacks: video→image+sound, gates→independent sections, physics→light smoothing, variable lobby→fixed 2 players.

## Definition of done (demo)

- Two or more people on different machines join over the internet, play a generated maze with gates, one person hits a wall, and everyone sees the uploaded prank video full-screen. Solo mode also works offline.
