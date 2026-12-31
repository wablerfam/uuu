.PHONY: build fmt perf serve setup test test-browser

# Builds the library and examples (puts examples/*/main.bc.js and index.html in _build)
build:
	opam exec -- dune build @default

# Formats with ocamlformat (rewrites files)
fmt:
	opam exec -- dune fmt

# Measures performance. atom in node, rendering in headless Chrome (presses perf/rows with the js-framework-benchmark operations).
# Builds in release like a shipped app (in dev, js_of_ocaml compiles per module without optimizing, nearly 2x slower)
perf:
	opam exec -- dune build --profile release @default
	node _build/default/perf/atom/main.bc.js
	node perf/browser.mjs

# Builds and serves examples at http://localhost:8080/
serve: build
	opam exec -- dune exec examples/serve.exe

# Creates an opam root in .opam/ and installs the uuu.opam dependencies and dev tools (first time only)
setup:
	opam init --bare --no-setup -y
	opam switch create default --empty
	opam install . --deps-only --with-dev-setup --no-depexts -y

# Runs the atom tests and the 05_verified and 06_net checks in node (without caching results)
test:
	opam exec -- dune test --force

# Runs and checks examples in headless Chrome (set the Chrome path with the CHROME environment variable)
test-browser: build
	node test/browser.mjs
