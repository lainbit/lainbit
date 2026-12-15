<p align="center">
  <img src="frontend/public/logo.svg" width="96" alt="">
</p>

<h1 align="center">lainbit</h1>

<p align="center">
  Study computer science like a degree, one free course at a time.<br>
  <a href="https://lainbit.vercel.app"><b>lainbit.vercel.app</b></a> · <a href="README.pt-BR.md">Leia em português</a>
</p>

<p align="center"><img src="docs/banner.webp" alt="lainbit"></p>

Free CS lectures are everywhere, but they come in pieces. lainbit puts whole
university courses in order, so you can study computer science the way a degree
would teach it.

There are 8 semesters. The first one starts with Python and some math, the
fourth gets to algorithms, C and databases, and the last ones cover compilers,
operating systems, machine learning and distributed systems. Each of the 43
disciplines (33 required, 10 electives) follows a single course from the first
lecture to the last. Most were recorded at Brazilian public universities like
UNIVESP, UFABC, UFSCar and UFU. That adds up to around 1,070 lectures, roughly
350 hours.

You watch inside the app and write notes next to the video, stamped with the
minute you were at. Each module has a few goals to tick off, and anything worth
remembering can become a spaced repetition card. The course page tells you which
lecture comes next and, once you say how many hours a week you have, about when
you'd finish.

Every discipline also lists two or three books (free ones link to the online
edition) and a small project to build at the end.

Notes are plain blocks with a daily journal, links and backlinks. On the website
they stay in your browser. The local server saves them as Markdown files.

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
