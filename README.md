# DataScript OCaml

An OCaml 5 rewrite of DataScript, focused on matching the behavior of the ClojureScript implementation while providing a native OCaml API and js_of_ocaml build support.

This project is still under active development. Compatibility with upstream DataScript is verified through OCaml tests and cross-runtime parity checks against the ClojureScript implementation.

See [docs/compatibility.md](docs/compatibility.md) for explicit compatibility
boundaries that are intentionally OCaml-specific.

## Goals

- Preserve DataScript semantics for transactions, datoms, indexes, entities, pull, and query.
- Keep public APIs close enough to upstream behavior that Logseq can share the same data model assumptions.
- Support native OCaml and js_of_ocaml runtimes.
- Prefer clear OCaml implementations over shortcuts that change observable behavior.

## Query timeouts

Set `:timeout` to a positive integer in milliseconds in a vector or map query.
For example, `q_string db "[:find ?e :where [?e :name] :timeout 500]"`
gives each execution 500 ms. For a hand-built OCaml query, add
`Input_timeout_ms 500L` to `query.inputs`. It consumes no argument.

Queries run without a time limit by default. A nested query inherits the
earlier of its own deadline and its parent's. Execution checks the deadline
cooperatively, including during joins and recursive pulls. A blocking callback
can run until it returns. Expiration raises `Query_timeout` with a message.

Use `with_timeout_ms 500L (fun () -> pull_many_string db "[*]" ids)`
to share a single 500 ms deadline across the entire batch. The same wrapper
works with standalone pulls and queries.

## Development

### Toolchain

This repository is built and tested with the fixed Logseq OCaml toolchain.
Native targets use:

- OCaml 5.5.2 (`ocamlc` and `ocamlopt`)
- opam CLI 2.6.1
- Dune 3.24.2

JavaScript targets additionally use:

- Melange 7.0.1-55
- js_of_ocaml 6.5.0
- js_of_ocaml-compiler 6.5.0 (companion of js_of_ocaml)

Node.js is required for js_of_ocaml smoke tests and cross-runtime checks.

These versions are pinned as a set. Do not upgrade any of them independently.
Changing the toolchain requires explicit coordinated approval across the
affected Logseq OCaml repositories; after approval, refresh the repository's
lockfiles, CI lanes and caches, this documentation, and rerun the tests.

Concrete setup and check from a fresh checkout:

```sh
opam --version # must print 2.6.1
opam switch create . --no-install --yes \
  --packages=ocaml-base-compiler.5.5.2,dune.3.24.2,melange.7.0.1-55,js_of_ocaml.6.5.0,js_of_ocaml-compiler.6.5.0
opam pin add --no-action . -y
opam install . --deps-only --with-test -y
bash script/check_toolchain.sh
```

The switch invariant holds the exact compiler and build tools, so subsequent
opam installs cannot float Dune or the JavaScript backends. The check script
verifies the installed tool and package versions. CI runs the same check after
dependency installation and before builds.

Common commands:

```sh
opam exec -- dune build
opam exec -- dune runtest
```

Cross-runtime parity checks compare this implementation with the upstream ClojureScript DataScript behavior:

```sh
git clone https://github.com/logseq/datascript.git _deps/datascript
cd _deps/datascript && lein with-profile test cljsbuild once release && cd -
dune build test/cross_runtime_ocaml.exe
bash test/cross_runtime_parity_test.sh _build/default/test/cross_runtime_ocaml.exe script/cross_runtime_upstream.js
```

By default, the parity script expects an upstream DataScript checkout at
`_deps/datascript`. Set `UPSTREAM_DATASCRIPT_REPO` or `UPSTREAM_DATASCRIPT_JS`
to use a different checkout or compiled JS bundle.

## Repository Layout

- `type/`: shared public type definitions
- `impl/`: implementation modules
- `test/`: unit, integration, js_of_ocaml, and cross-runtime tests
- `examples/`: small executable examples
- `bench/`: benchmark entry points
- `script/`: parity and benchmark helper scripts

## Credits

This project is a port of DataScript's ideas and behavior to OCaml.

Primary credit goes to the upstream DataScript ClojureScript project:

- https://github.com/tonsky/datascript

The OCaml implementation is written independently, but upstream DataScript remains the semantic reference for compatibility work.
