# Knot Alone

A cozy co-op maze prank game for 2–4 pals, straight from the *"Knot Alone —
Multiplayer Maze Prank Game"* design spec (V4). Everyone shares one
labyrinth as little cursor-guys; three pals must each arm their
color-matched pressure plate, then the runner escapes through the exit. If
**anyone** kisses a wall — or bumps into a pal — a prank clip plays
fullscreen, unmuted and unskippable, on *every* screen, and the level
restarts. Lose together, win together.

It is an homage to the 2003 *Scary Maze Game*: corridors tighten level by
level (63 px down to 10 px), "pinches" squeeze doorways from level 5 on,
and with **classic mode** on, level 10's final pinch fires the clip no
matter how carefully you steer — the trap is the ending.

Everything is OCaml: maze generation and collision are one shared library
compiled both natively (server) and to JavaScript via js_of_ocaml (client,
where a canvas mirrors the Graphics-style API).

## Quick start

```bash
make run          # builds server + client (release), serves on :8080
```

Open `http://localhost:8080`, make a room, and send the join link to your
pals. No accounts; rooms are 4-letter codes. To play across the internet,
run it on a box with a public address (see Deploying).

- **Play**: your cursor is you. Touch the START box to go live, then follow
  your color's stripe. Plates arm for good when their owner touches them;
  the exit unlocks when all three are armed; the runner (last pal to join)
  finishes it.
- **Fail**: touching a wall, bumping a pal (outside the START hearth),
  leaving the window, or jumping the cursor more than 40 px in one tick.
  Whoever fails, *their* prank clip plays on everyone's screen.
- **Prank clips**: every pal can upload their own in the lobby (video, ≤
  15 MB; the first ~5 s play). No clip? A built-in goofy dancing stick
  figure with a loud chiptune fills in.
- **Classic mode** (host toggle, on by default): the level-10 homage trap.
  Turn it off to make The Needle honestly beatable.
- **Solo** counts too: plates auto-arm and it plays exactly like the
  original scary maze.

## Layout

| Where | What |
|---|---|
| `lib/maze` | mulberry32 RNG, recursive-backtracker grids, the level atlas, pixel geometry + the wall test |
| `lib/protocol` | sexp wire messages, shared timing/pal constants |
| `lib/engine` | the io-free room state machine — every game rule, fully expect-tested |
| `app/server` | Async + `cohttp_async_websocket` server: rooms, 30 Hz ticks, timers, clip storage, static files |
| `app/client` | js_of_ocaml browser client: canvas Graphics mirror, lobby, scene, prank overlay, WebAudio |
| `tools` | `seed_search` (bakes atlas seeds) and `e2e_bot` (four-bot live-server drill) |
| `static` | `index.html`, `style.css` (+ `client.js` build output) |

The server is authoritative: clients stream cursor positions at 30 Hz and
the server owns collision, plate arming and win/fail. Mazes are never sent
over the wire — both ends generate identical geometry from the same seed
(Int32-exact RNG, so native and JS agree bit for bit).

## Testing

```bash
make test         # expect tests: maze atlas pins, protocol roundtrips,
                  # full engine game transcripts (win, wall kiss, bump,
                  # teleport, window-leave, solo, classic trap)
make run          # in one terminal (or PORT=8091 make run)
make e2e          # in another: four websocket bots create a room, upload
                  # a clip, win level 1, then fail on purpose and watch
                  # the restart — against the real server
```

## Deploying

- `PORT=80 make run`, or `./_build/default/app/server/main.exe -port 8080`.
- The server binds `0.0.0.0`; anyone who can reach the port can play (open
  your cloud security group / port-forward).
- For HTTPS put it behind any TLS-terminating proxy (Caddy, nginx);
  websockets ride the same port at `/ws` and the client picks `wss:`
  automatically on https pages. Unmuted autoplay is friendliest over
  https.
- Rooms and clips live in memory: a room vanishes when its last pal
  disconnects.

## Deviations from the design spec (and why)

- **Server stack**: the spec suggests Dream websockets. Dream's
  dependencies (`digestif`, `hpack`, `unstrctrd`) do not compile on this
  repo's OxCaml (`5.2.0+ox`) switch, so the server uses Jane Street's
  `cohttp_async_websocket` — which also matches this repo's CLAUDE.md
  Async conventions. Wire protocol and behavior are as specced.
- **`levels.js`**: the spec defers algorithm/seeds/geometry to a
  `levels.js` that wasn't available. Generation was re-derived from the
  spec's own constraints; `tools/seed_search.exe` bakes, per level, the
  first seed whose maze reproduces the atlas dead-end count *and* admits
  legal goal/pinch placement. Every printed atlas number (grid, corridor,
  pinch, dead ends, par) is honored; the wall layouts necessarily differ
  from the atlas screenshots.
- **Prank clips are self-serve**: the spec has the host assigning clips;
  by request, each pal uploads their own instead. On a fail, the *culprit's*
  clip plays everywhere.
- **Bump rule** (added by request): two live pals within 8 px (two dot
  radii) fail the team — `Bumped` is a first-class fail cause. The START
  box is a safe hearth so spawning together is fine.
- **Canvas origin**: the Graphics-mirror draws with a top-left origin to
  match design/mouse coordinates, not Graphics' bottom-left (documented in
  `canvas_graphics.mli`).
