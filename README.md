# aoc-lib

Shared helpers for my Advent of Code solutions (Scala 3): grids, points, graph search,
cycles, parsers and a bit of math.

Use it from an sbt project as a source dependency, pinned to a tag:

```scala
lazy val aocLib = RootProject(uri("https://github.com/lupari/aoc-lib.git#v1.0.0"))
lazy val root   = (project in file(".")).dependsOn(aocLib)
```
