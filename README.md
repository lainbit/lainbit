<p align="center">
  <img src="frontend/public/logo.svg" width="88" alt="lainbit logo">
</p>

<h1 align="center">lainbit</h1>

<p align="center">
  A free, self-taught computer science curriculum with notes and spaced repetition built in.<br>
  <a href="https://lainbit.vercel.app"><b>Start studying</b></a> · <a href="README.pt-BR.md">Português</a>
</p>

<p align="center"><img src="docs/banner.webp" alt="lainbit, a computer science study app"></p>

lainbit turns complete free university courses into an 8-semester computer
science degree you can follow on your own. Python, discrete math, data
structures, algorithms, operating systems, networks, compilers, machine learning:
each discipline is one full course, in order, with a place to take notes and
review what you learned.

- 43 disciplines, 33 required and 10 electives, with prerequisites mapped
- Lecture notes stamped with the minute of the video
- Spaced repetition cards and goals for every module
- Books and a hands-on project for each discipline
- Block notes, daily journal and backlinks, saved in the browser or as Markdown

<table>
  <tr>
    <td><img src="docs/course.webp" alt="Computer science course page with semesters and the next lecture"></td>
    <td><img src="docs/discipline.webp" alt="Data structures discipline with modules, goals and lectures"></td>
  </tr>
</table>

## Human body

For biology, there is an [interactive human body](https://lainbit.com/app#/vestibular/anatomia) with a muscle map,
regions, organ systems and a 3D view. The models come from
<a href="https://dbarchive.biosciencedbc.jp/en/bodyparts3d/lic.html">BodyParts3D, © The Database Center for Life Science</a>, CC BY 4.0.

## Run locally

Needs GHC 9.6+, Cabal and Node.

```sh
cd frontend && npm install && npm run build && cd ..
cabal run lainbit
```

Open http://localhost:4747. Notes are saved as Markdown in `data/`. Run the
tests with `cabal test all`, or build the browser-only site with
`npm run site` inside `frontend`.

`core` holds the rules, the curriculum and the tests, `backend` the web server,
`storage` the files on disk, `frontend` the PureScript app and `desktop` a
native window that is still in progress.
