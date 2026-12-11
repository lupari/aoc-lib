# aoc-lib

[![Test](https://github.com/lupari/aoc-lib/actions/workflows/test.yml/badge.svg)](https://github.com/lupari/aoc-lib/actions/workflows/test.yml)

Shared helpers for my Advent of Code solutions in Scala 3.

## Usage

Releases are served by [JitPack](https://jitpack.io/#lupari/aoc-lib), built from the git tags.
In `build.sbt`:

```scala
resolvers += "jitpack" at "https://jitpack.io"
libraryDependencies += "com.github.lupari" % "aoc-lib" % "2.0.0"
```

Note the single `%`: the artifact has no `_3` suffix.

## Contents

Everything lives in the `aoclib` package (`lib` before 2.0.0), for example
`import aoclib.Graphs.bfs`.

| Object | What's in it |
|---|---|
| `Graphs` | `dfs`, `bfs` (single or multiple starts), `dijkstra`, `aStar`, `floodfill`, `tsort`, `bronKerbosch` |
| `Points` | `Point` with neighbours, rotation and distances, plus `Line`, `Dir`, `Box` and `Point3` |
| `GridExtensions` | `Grid[A]` as `Map[Point, A]`, parsing with `toGrid`/`toIntGrid`, lookup and printing |
| `Input` | reading puzzle input from resources as a string, lines or a grid |
| `Search` | `binSearch`, `UnionFind` and `memoize` |
| `Cycles` | Brent's cycle detection |
| `LinearSystem`, `Rational` | exact solving of linear equations |
| `Parsers` | arithmetic expressions with custom operator precedence |
| `Math`, `Numbers`, `NumberExtensions` | gcd/lcm, series, number bases, exact division and non-negative modulo |
| `IteratorExtensions`, `MapExtensions`, `StringExtensions` | small collection helpers |

## Development

```
sbt test                                      # run the tests
sbt clean coverage test coverageReport        # with a coverage report in target/scala-*/scoverage-report
```

GitHub Actions runs the tests with coverage on every push to `main`, on tags and on pull requests.

## Releasing

1. Set `version` in `build.sbt` to the new number, for example `1.0.1`.
2. Commit, then tag the commit with the same number (no `v` prefix) and push the tag.
3. Update the version in the projects that need the change.

JitPack builds a version the first time it's requested and keeps it forever, so never move or
reuse a tag.
