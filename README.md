<p align="center">
  <img src="frontend/public/logo.svg" width="96" alt="">
</p>

<h1 align="center">lainbit</h1>

<p align="center">
  A self-taught computer science degree, one free course at a time.<br>
  <a href="https://lainbit.vercel.app"><b>lainbit.vercel.app</b></a> · <a href="README.pt-BR.md">Leia em português</a>
</p>

<p align="center"><img src="docs/banner.webp" alt="lainbit"></p>

Lainbit turns the free lectures that universities already publish into a full
computer science degree: 8 semesters, 33 core disciplines and 10 electives. Each
discipline follows one complete course from start to finish, mostly from
Brazilian public universities such as UNIVESP, UFABC, UFSCar and UFU, so you
never stitch together loose videos.

- **A real curriculum.** About 1,070 lectures and 350 hours, ordered so that
  every prerequisite comes first, from your first program to compilers,
  operating systems, machine learning and distributed systems.
- **Watch, take notes, review.** Lectures open in a focused room with
  timestamped notes, goals to tick per module and spaced repetition cards.
- **Know where you stand.** The course page shows your semester, your next
  lecture and the month you will finish at the pace you choose.
- **Books and projects.** Two or three classic books per discipline, free ones
  marked, and a hands-on project to close each one.
- **Your notes, your way.** Block notes with daily journal pages, links and
  backlinks, kept in your browser or as Markdown files on disk.

The interface is in Portuguese.

<table>
  <tr>
    <td><img src="docs/course.webp" alt="Course page with semesters, next lecture and finish date"></td>
    <td><img src="docs/disciplina.webp" alt="A discipline with its modules, goals and lectures"></td>
  </tr>
  <tr>
    <td colspan="2"><img src="docs/areas.webp" alt="Areas of computer science, each with its map of disciplines"></td>
  </tr>
</table>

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
