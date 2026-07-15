.PHONY: build run test e2e seeds clean

build:
	dune build --profile release app/server/main.exe app/client/main.bc.js
	cp -f _build/default/app/client/main.bc.js static/client.js

run: build
	./_build/default/app/server/main.exe

test:
	dune runtest

# Needs a server already listening (default port 8091):
#   PORT=8091 make run   (in another terminal)   then   make e2e
e2e:
	dune exec tools/e2e_bot.exe -- -port 8091

seeds:
	dune exec tools/seed_search.exe

clean:
	dune clean
	rm -f static/client.js
