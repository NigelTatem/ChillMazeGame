# Handoff: STEADY! — Co-op Prank Maze Game

## Overview
STEADY! (working title) is a 1–4 player cooperative online maze game for a desktop **OCaml Graphics** client + authoritative server. Players steer physics-smoothed cursors through per-player maze sections; some corridors are dependency-gated until a teammate finishes. Everyone finishing = win. Anyone grazing a wall = everyone loses and a friend-uploaded prank video plays fullscreen.

## About the Design Files
`Steady Game Design Spec.dc.html` (+ `support.js`) is a **design reference created in HTML** — open it in a browser to see annotated screen mockups. It is NOT production code. The task is to **recreate these designs in OCaml using the Graphics library** (flat fills, rects, circles/arcs, polygons — no alpha, no gradients), per the project brainstorm. This README is self-sufficient; the HTML adds visuals.

## Fidelity
**High-fidelity.** Colors, sizes, spacing, and copy are final intent — reproduce them. Maze layouts inside mockups are illustrative only; real layouts come from the generator spec below. All numeric values are tuned starting points: keep ratios, playtest the rest.

---

## Design Tokens

### Palette (exact `Graphics.rgb` values)
| Token | RGB | Hex | Usage |
|---|---|---|---|
| paper | 246 241 231 | #F6F1E7 | maze floor, screen bg |
| paper-dim | 236 228 211 | #ECE4D3 | HUD bar, panels |
| wall-fill | 233 224 203 | #E9E0CB | wall islands (ink outline) |
| ink | 43 40 35 | #2B2823 | outlines, text, loss slam bg |
| ink-soft | 110 103 90 | #6E675A | secondary text, disabled |
| poppy (P1) | 226 114 91 | #E2725B | Dot; also error/alert accents |
| sky (P2) | 95 158 199 | #5F9EC7 | Boxy |
| sprout (P3) | 127 169 107 | #7FA96B | Pip; success states |
| honey (P4) | 217 164 65 | #D9A441 | Gem |
| void | 20 18 15 | #14120F | prank video letterbox |

**No alpha → pre-mixed tints:** `tint50 = round(0.5·color + 0.5·paper)`, `tint75 = round(0.25·color + 0.75·paper)`. Used for cursor trails, opened gates, ghost cursors. (poppy50 #ECB2A1, poppy75 #F1D1C4; sky50 #ABC8D7, sky75 #D0DCDF; sprout50 #BBCDA9, sprout75 #D8DFC8; honey50 #E8CB94, honey75 #EFDEBD.)
**Dim (finished/dormant sections):** 4px checker dither of paper + paper-dim.

### Type — bitmap font only
Ship one **5×7 bitmap font** (A–Z, 0–9, `. : / ! ? …`), drawn as fill_rects at integer scales; round 1px corners at scale ≥4.
- SLAM ×8 — win/loss headlines
- TITLE ×5 — screen titles, big buttons
- LABEL ×3 — names, chips, HUD
- SMALL ×2 — hints, timers, toasts

### Shape rules
- Everything rounded: rounded rect = rect + 4 corner fill_circles. Wall corner radius 8px.
- Outlines drawn as a larger shape underneath the fill (never stroke): 3px ink on interactive, 2px on chips.
- Buttons are pills (radius = height/2). Primary = ink fill + paper text; secondary = paper fill + 2px ink outline; disabled = ink-soft outline/text on paper-dim.
- Motion = stepped, no easing: gate fade = 3 tint swaps over 240ms; loss slam scales ×3→×1 over 4 frames; screen shake ±6px for 300ms; trail = 5 ghosts sampled every 30ms.

---

## Characters & Cursors
Four mascots, distinct **shape + color** (colorblind-safe), same face (2 ink dot eyes + small arc smile):
| ID | Name | Color | Shape |
|---|---|---|---|
| P1 | DOT | poppy | circle |
| P2 | BOXY | sky | rounded square |
| P3 | PIP | sprout | triangle |
| P4 | GEM | honey | diamond |

- **One hitbox for all: circle r = 12px.** Sprites fit strictly inside a 24px box — visuals never exceed collision. Draw the hitbox faintly in-game (dashed ink-soft circle).
- In-maze cursor: 24px mascot, 3px ink outline, trail of 5 ghosts (tint50→tint75, 10→4px).
- Name tag: LABEL×2 in player color, 16px above cursor; hidden while moving >500px/s.
- Ghost mode (after finishing): tint75 fill, dashed ink-soft outline, no face, no collision, roams whole maze; click = cheer ping (paper ripple, rate-limit 1/s).
- Select: click card to claim/swap (first-come, server resolves races); names ≤8 chars; swap clears ready.

## Screens (all 1280×800; HUD bar 1280×80 top)
See HTML mockups for layout. Summary:
- **S0 Title:** logo (SLAM), tagline, HOST MAZE (primary pill) + JOIN with code field `KIWI-__`, nickname line.
- **S1 Lobby:** top bar = room code chip + COPY CODE + "3/4 JOINED". Four character cards centered (claimed = 3px ring in char color + owner name + READY chip filled in char color; open slot = dashed card with code). Bottom bar = PRANK SETUP chip (poppy dot if any player has no video), hint text, START MAZE (host-only, disabled until all ready).
- **S2 Prank setup:** one row per player: shape icon, name, state (file chip + "SENT TO ALL" / progress bar % / "default · airhorn_baby.mp4" / dashed "+ ADD A VIDEO"), action pill. Others' files are never shown — only status. Footer: `mp4/webm · ≤20MB · ≤30s · plays fullscreen to EVERYONE (yes, you too)`.
- **S3 Gameplay:** HUD = room chip, player chips (shape + name + `in maze` / `DONE 0:41`), timer (TITLE scale). Maze below (see generator). Spawn pad = dashed circle in owner color; goal pad = filled circle in owner color with owner's shape punched out in paper. Gate = 12px dashed bar in the **opener's** color, dashes scroll 12px/0.9s, tag `WAITS FOR {NAME}` → `GATE OPEN!`; unlock = 3-step tint fade. Finished teammate: banner `{NAME} MADE IT! — {NAME2}, YOUR GATE IS OPEN` (1.5s), their section dims (checker dither), chip flips to DONE.
- **S5 Win:** `ESCAPED!!` (SLAM), sub `all {N} made it · {time} · maze #{seed}`, ≤3 stat chips (fastest / clutch = smallest wall clearance survived / gates opened), buttons RUN IT BACK (primary) · HARDER MAZE · LOBBY (host-only; others "waiting for host…"). Confetti = 40 flat squares/circles in player colors, 60–120px/s, step rotation.
- **S6 Loss (3 beats):** ① SLAM 0.8s unskippable — ink bg, `YOU LOST!!` rotated −3°, shake ±6px 300ms, culprit chip in their color, air-horn sting. ② PRANK VIDEO ≤30s — fullscreen on void, caption `{file} · uploaded by {NAME}`, progress bar, "sit tight."; ESC hides locally after 10s. ③ BLAME REPORT — per-player rows (culprit row tinted their tint50, `TOUCHED A WALL @ {t}`; others `survived {t} · {pct}% cleared` or `FINISHED · {t}`), random quip, RUN IT BACK / LOBBY.
- **S7 Connection:** (a) any client silent >600ms → server PAUSE, all freeze, toast `CONNECTION WOBBLY — maze frozen for everyone · retry {n}/5` (~10s), resume with mini 3-2-1. (b) player left → modal; their unfinished gates auto-open after 5s, section goes dormant (dither), continue at N−1; host migrates to oldest connection. (c) upload failed → poppy toast + default fallback. Toasts: one slot bottom-center, poppy = error / paper = info, auto-dismiss 4s.

## Maze Generation (deterministic per seed)
Metrics: play area 1280×720; cell pitch 104px (88 corridor + 16 wall); 4P quadrants use 88px pitch (72 corridor); wall corner radius 8 (visual = collision); divider 16px solid ink; gate bar 12px; goal pad r=32; spawn safe r=34; solution path 22–30 cells solo / 16–22 per section co-op; ≥2 decoy branches depth 3–5.

Layouts: N=1 full field, no gates · N=2 vertical halves, 1 gate · N=3 thirds, 2 gates · N=4 quadrants (2×2), 3 gates.

Pipeline:
1. Server rolls int64 seed; every client generates identically (**splitmix64** PRNG, integer-only).
2. Split into N sections; coarse grid at pitch.
3. Recursive backtracker per section; spawn = bottom-band cell; goal = farthest top-band cell by BFS depth.
4. Trim dead ends deeper than 5; keep ≥2 decoys depth 3–5.
5. Merge wall cells into rounded-rect **islands** (greedy rect merge, radius-8 corners). Collision = same shape: hit iff `dist(cursor, inset_rect) < 8 + 12`.
6. Gates: exactly N−1, dependencies form a random **DAG** (chain or tree — acyclic, no deadlocks). One random player = OPENER (no gate, +15% path length). Gate sits on the solution path at 55–70% depth. Validate solvability + topological order via BFS; reroll ≤8 then relax gates.

## Cursor Physics & Collision
```
every tick (60 Hz fixed, accumulator):
  m ← raw mouse (window coords)
  if |m − p| > 0.4px:
    p += (m − p) · (1 − exp(−14·dt))   ; chase
  clamp |Δp| ≤ 1400·dt                 ; speed cap
  for s in sweep(p_prev → p, ≤6px steps):
    if dist(s, wall_inset_rect) < 8+12 → LOSS
    if locked_gate_overlap(s)          → LOSS
  if dist(p, my_goal_center) < 32      → FINISH
```
λ=14 s⁻¹ (tune 10–18); speed cap 1400px/s; deadzone 0.4px; hitbox r=12; sweep ≤6px; spawn grace 1.2s + safe r=34; net send 30Hz. On GO: hide OS cursor, warp to spawn; leaving window → PAUSE request.

Fairness contract: clients detect collision only for their OWN cursor (zero-lag); server accepts first LOSS report, ignores rest; remote cursors are cosmetic (interp 100ms behind); FINISH validated server-side (last synced pos within 64px of goal); GATE_OPEN carries server timestamp and clients forgive locked-gate hits within 250ms after it.

## Game Flow / State Machine
TITLE → LOBBY ⇄ PRANK SETUP → COUNTDOWN (3×700ms, `steady… / hands ready… / GO!!`, maze visible, input locked) → PLAYING → per-player FINISHED (ghost + pings) → all finished = WIN → RESULTS → LOBBY. From PLAYING: any wall touch → LOSS SLAM 0.8s → PRANK VIDEO ≤30s → BLAME REPORT → LOBBY. Rematch skips prank setup (videos persist for lobby lifetime). ESC in maze: "you can't pause co-op — don't die" + LEAVE only. RUN IT BACK = new seed; HARDER MAZE = +20% path, −12px corridor.

## Networking
One TCP connection per client, TCP_NODELAY, newline-delimited JSON; non-blocking `select()` inside the Graphics poll loop. Single authoritative room.

| Event | Dir | Payload / notes |
|---|---|---|
| HELLO / WELCOME | C→S / S→C | name, ver → playerId; version mismatch rejects |
| LOBBY_STATE | S→C | full snapshot (players, chars, ready, videoStatus) on every change |
| PICK_CHAR / READY | C→S | charId / bool; server resolves claim races |
| VID_META / VID_DATA / VID_PUSH / VID_OK | both | name, bytes, sha1; 64KB chunks; fan-out; verify |
| START | S→C | seed, N, sectionMap, gateDAG — clients gen maze locally |
| CURSOR / CURSORS | C→S / S→C | x,y @30Hz each way; cosmetic; interp 100ms; drop-oldest |
| FINISH → GATE_OPEN | C→S / S→C | validate; gateId + server timestamp |
| LOSS → LOSS_ALL | C→S / S→C | x,y → culprit, videoOwner, t; first report wins |
| WIN | S→C | times[], stats |
| PING_EMOTE | both | x,y; rate-limit 1/s server-side |
| PAUSE / RESUME / BYE | S→C | freeze-for-all on silence >600ms |

## Prank Module
UPLOAD (lobby; ≤20MB, ≤30s, mp4/webm) → VALIDATE (ext, size, sha1) → FAN-OUT to all clients **before countdown** (countdown blocked while transfers in flight) → PRE-BAKE on receipt: ffmpeg → 640×360 frames @15fps raw RGB + audio.wav → PLAY ON LOSS: blit frames ×2 on void while shelling `aplay`/`afplay`, resync every 30 frames (drift <70ms). Victim selection: random video whose owner ≠ culprit; none uploaded → bundled `airhorn_baby.mp4`. Lobby toggle "spooky pranks OK?" (off = volume 70% + 0.5s INCOMING frame). Module boundary `Prank.play : unit -> unit` so the cut-line fallback (hardcoded image + loud sound) swaps invisibly.

## Copy Deck
Voice: lowercase-cozy hints, LOUD PIXEL CAPS moments; teeth only in blame quips. `{NAME}` = character name.
- Title: `STEADY!` · "a co-op maze about not touching things" · HOST MAZE · JOIN
- Lobby: READY · PICKING… · OPEN SLOT · START MAZE · "start unlocks when everyone is ready" · "share KIWI-42 — maze scales to 1–4" · toasts "room full (4/4) — sorry!", "match in progress — try after this round". Room codes: WORD-2digits from 64-word fruit/animal list.
- Prank: "anyone touches a wall → everyone watches. choose wisely." · SENT TO ALL · "uploading… {pct}%" · REPLACE · UPLOAD YOURS · "+ ADD A VIDEO (or keep the default)"
- Countdown: "steady…" → "hands ready…" → "GO!!"
- In maze: banner "{NAME} MADE IT! — {NAME2}, YOUR GATE IS OPEN" · gate "WAITS FOR {NAME}" / "GATE OPEN!" · HUD "in maze / DONE {t} / away"
- Win: `ESCAPED!!` · "all {N} made it · {time} · maze #{seed}" · chips "fastest · {NAME} {t}" / "clutch · {NAME} cleared with {px}px to spare" / "gates opened · {n}"
- Loss: `YOU LOST!!` · "{NAME} TOUCHED A WALL" · "sit tight." · THE BLAME REPORT · quips: "everyone point at {NAME}." / "{NAME} had ONE job." / "a moment of silence for {NAME}'s steady hand."
- Connection: "CONNECTION WOBBLY — maze frozen for everyone · retry {n}/5" · "{name} LEFT THE MAZE — {char}'s gates auto-open in 0:05" · "UPLOAD FAILED — {reason}, falling back to default airhorn_baby.mp4"

## Build Order (with cut lines)
1. Window + render loop (1280×800, 60Hz fixed-tick accumulator, double buffer, bitmap font module)
2. Maze gen + draw (splitmix64; verify same seed = identical maze)
3. Physics cursor + collision solo (tune λ here — feel checkpoint)
4. Solo loop (title/lobby shells, countdown, goal, win/loss slam) — shippable solo
5. Server + lobby sync (protocol through START, remote cursor ghosts)
6. Sections + gates (DAG, FINISH/GATE_OPEN, ghosts + pings, S7 handling)
7. Prank pipeline (default fallback first, uploads second)
8. Juice pass (trails, shake, confetti, dither dim, gate fades, sfx, quips)

Cut lines, in order, each behind a module boundary: uploads → hardcoded prank asset · gates → independent sections · physics → light smoothing · variable lobby → fixed 2P · lobby polish → host auto-start.

## Assets
No external assets. Mascots, pads, gates, confetti are all primitive shapes per the shape rules. Two deliverables to produce: 5×7 bitmap font data, and a bundled default prank video (`airhorn_baby.mp4`) + air-horn sting sfx.

## Files
- `Steady Game Design Spec.dc.html` + `support.js` — open the HTML in a browser for annotated visual mockups of every screen (keep both files together).
