# Bici-O-Matic

[![CI](https://github.com/sieira/bici-o-matic/actions/workflows/ci.yml/badge.svg)](https://github.com/sieira/bici-o-matic/actions/workflows/ci.yml)

The application uses OCaml 5 and Dune. It needs the OCaml `graphics` package and an X server. On macOS, use XQuartz.

## Setup on this Mac

```sh
opam switch create bici-o-matic ocaml-system
PKG_CONFIG_PATH=/opt/X11/lib/pkgconfig opam install --switch=bici-o-matic graphics
```

The Makefile runs Dune in the `bici-o-matic` opam switch. Set `DUNE` when you use a different switch. The `bici-o-matic.opam` file lists the dependencies.

## Build and test

```sh
make lint   # Compile with Dune's default development warnings.
make test   # Run the OCaml tests with Dune.
make build  # Build build/default/src/main.exe.
make dist   # Copy the executable to dist/bici-O-matic.
make check  # Run lint, test, and dist in one command.
```

To run the GUI, start XQuartz and set `DISPLAY`. `make run` starts the program in the project directory. The program reads `Customers.txt` and `Operations.txt` from its working directory. Every accepted form and every deletion saves immediately, so a crash loses nothing. Selecting "Exit" writes the files again.

For an isolated run, copy the executable and start it from a separate working directory:

```sh
make dist
APP="$(pwd)/dist/bici-O-matic"
WORK=$(mktemp -d)
cd "$WORK"
DISPLAY=:0 "$APP"
```

Application source is in `src/`. Tests are in `test/`. Dune writes intermediate files to `build/`, and `make dist` copies the executable to `dist/bici-O-matic`.

## The original

The first version of this program is one Caml Light file. I wrote it at university long ago, and this repository keeps it unchanged in `docs/bici-O-matic.ml`. `docs/original.md` tells the story.

`src/model.ml` owns customers, operations, validation, and derived counts. `src/storage.ml` reads and writes the existing text format. `src/ui.ml` owns graphics widgets. `src/app.ml` connects forms to domain operations. `src/clock.ml` supplies the local date. `src/main.ml` connects the modules and starts the GUI.

Every layer returns failures as values. The domain, storage, and application layers do not raise; the only program-ending failure is the load error in `src/main.ml`, which reports on stderr and exits with status 1. GitHub Actions runs `make check` on every push.
