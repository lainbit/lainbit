# lainbit

Block notes, study roadmaps and spaced repetition for computer science and the
ENEM, Brazil's university entrance exam. The interface is in Portuguese.

## Run

Needs GHC 9.6 or newer, Cabal and Node.

```sh
cd frontend && npm install && npm run build && cd ..
cabal run lainbit
```

Open http://localhost:4747. Notes are Markdown files in `data/`. Set `PORT`,
`LAINBIT_DATA` or `LAINBIT_STATIC` to change the port, the notes folder or the
compiled frontend folder.

## Test

```sh
cabal test all
```

## Static site

```sh
cd frontend && npm install && npm run site
```

This writes `frontend/site`, which any static host can serve. Notes then stay in
the browser. `frontend/public/roadmap.json` mirrors the roadmap in `core`, so
change both together.

## Desktop

Work in progress, not compiled yet. Needs GHC 9.10 or newer, SDL3, SDL3_ttf and
pkg-config.

```sh
cd desktop && LAINBIT_DATA=../data cabal run lainbit-desktop
```

## Layout

- `core`: pure rules, roadmap content, editor model and tests
- `storage`: reads and writes the notes on disk
- `backend`: web server and HTTP API
- `desktop`: native window
- `frontend`: PureScript and React app, with the scripts that paint its art
