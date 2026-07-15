# Play STEADY! natively on your Mac

No VNC, no streaming — the game runs on your machine and only tiny game
messages cross the internet, so it feels like local play. Two pieces to
install: the game itself (OCaml) and `cloudflared` (carries the game's TCP
connection through Cloudflare).

## 1. One-time setup (~10 minutes)

```sh
# XQuartz: the OCaml graphics window needs X11 on macOS
brew install --cask xquartz    # then LOG OUT AND BACK IN once (or reboot)

# OCaml toolchain + the game's three dependencies
brew install opam cloudflared
opam init -y
eval $(opam env)
opam install -y dune graphics yojson

# the game
git clone <REPO_URL> steady && cd steady
dune build
```

## 2. Every time you play

Terminal tab 1 — open the tunnel to the game server (leave it running):

```sh
cloudflared access tcp --hostname GAME_HOSTNAME --url localhost:7777
```

Terminal tab 2 — launch the game (XQuartz starts automatically):

```sh
cd steady && eval $(opam env)
dune exec bin/client.exe
```

The client connects to `localhost:7777`, which cloudflared forwards to the
real server. On the title screen: type a nickname, then HOST MAZE (first
person) or type the host's room code and JOIN.

## Troubleshooting

- **"COULD NOT REACH SERVER 127.0.0.1:7777"** — the cloudflared tab isn't
  running (or was closed). Restart it, then click HOST/JOIN again.
- **No window appears / "Cannot open display"** — XQuartz isn't running or
  you skipped the post-install logout. Open XQuartz once manually, then
  `export DISPLAY=:0` and retry.
- **Wrong OCaml?** Any OCaml ≥ 5.0 works: `opam switch create 5.2.0` if
  your default switch is older.
