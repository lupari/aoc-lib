package aoclib

import aoclib.Graphs.*
import aoclib.GridExtensions.*
import aoclib.Points.Point
import org.scalatest.*

class GraphsSpec extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  // a -> b -> d, a -> c -> d, plus an unreachable e
  val edges: Map[Char, List[Char]] =
    Map('a' -> List('b', 'c'), 'b' -> List('d'), 'c' -> List('d'), 'd' -> Nil, 'e' -> List('a'))

  // a -7- b, a -2- c, c -3- b, b -1- d, c -8- d
  val weighted: Map[Char, Set[(Char, Int)]] = Map(
    'a' -> Set('b' -> 7, 'c' -> 2),
    'b' -> Set('d' -> 1),
    'c' -> Set('b' -> 3, 'd' -> 8),
    'd' -> Set(),
    'e' -> Set()
  )

  // 0 - 1 - 2 - ... - 10
  def line(n: Int): List[Int] = List(n - 1, n + 1).filter(m => m >= 0 && m <= 10)

  "dfs" should "find every node reachable from the start" in {
    dfs('a')(edges).toSet should be(Set('a', 'b', 'c', 'd'))
  }

  it should "visit a node only once even when it is queued twice" in {
    var expanded = List.empty[Char]
    val graph    = Map('a' -> List('b', 'c'), 'b' -> List('c'), 'c' -> Nil)
    dfs('a') { n =>
      expanded = n :: expanded; graph(n)
    }.toSet should be(Set('a', 'b', 'c'))
    expanded.sorted should be(List('a', 'b', 'c'))
  }

  it should "handle long chains without overflowing the stack" in {
    dfs(0)(n => if n < 100000 then List(n + 1) else Nil).size should be(100001)
  }

  it should "list every path to the goal" in {
    dfs.search('a')(edges)(_ == 'd').toSet should be(Set(Seq('a', 'b', 'd'), Seq('a', 'c', 'd')))
  }

  it should "count paths without listing them" in {
    // a 20 x 20 lattice has C(40, 20) monotone paths
    val paths = dfs.countPaths((0, 0)) { case (x, y) =>
      List((x + 1, y), (x, y + 1)).filter((a, b) => a <= 20 && b <= 20)
    }(_ == (20, 20))
    paths should be(137846528820L)
  }

  "bfs.traverse" should "give the distance to every reachable node" in {
    bfs.traverse('a')(edges) should be(Map('a' -> 0, 'b' -> 1, 'c' -> 1, 'd' -> 2))
  }

  it should "stop at maxDepth" in {
    bfs.traverse(0, maxDepth = 3)(line).keySet should be(Set(0, 1, 2, 3))
  }

  "bfs.traverseFrom" should "measure distance to the nearest start" in {
    bfs.traverseFrom(List(0, 10))(line).toList.sorted.map(_._2) should be(
      List(0, 1, 2, 3, 4, 5, 4, 3, 2, 1, 0)
    )
  }

  it should "give an empty map without starts" in {
    bfs.traverseFrom(List.empty[Int])(line) should be(Map.empty)
  }

  "bfs.search" should "return the shortest path including both ends" in {
    bfs.search(0)(line)(_ == 4) should be(Some((4, List(0, 1, 2, 3, 4))))
  }

  it should "return None when the goal can't be reached" in {
    bfs.search('a')(edges)(_ == 'e') should be(None)
  }

  // Like weighted, but every weight is a billion times larger, beyond the range of Int
  val far: Map[Char, Set[(Char, Long)]] =
    weighted.view.mapValues(_.map((n, w) => n -> w * 1000000000L)).toMap

  "dijkstra" should "find the cheapest path, not the shortest" in {
    dijkstra.search('a')(weighted)(_ == 'd') should be(Some((6, List('a', 'c', 'b', 'd'))))
  }

  it should "report the goal and its cost" in {
    dijkstra('a')(weighted)(_ == 'd')._2 should be(Some(('d', 6)))
  }

  it should "give all distances when the goal is unreachable" in {
    dijkstra('a')(weighted)(_ == 'e') should be(
      (Map('a' -> 0, 'b' -> 5, 'c' -> 2, 'd' -> 6), None)
    )
  }

  it should "take Long weights and give Long costs" in {
    dijkstra('a')(far)(_ == 'e') should be(
      (Map('a' -> 0L, 'b' -> 5000000000L, 'c' -> 2000000000L, 'd' -> 6000000000L), None)
    )
    dijkstra.search('a')(far)(_ == 'd') should be(Some((6000000000L, List('a', 'c', 'b', 'd'))))
  }

  it should "take neighbors as any collection, such as a List" in {
    dijkstra('a')(weighted.view.mapValues(_.toList).toMap)(_ == 'd')._2 should be(Some(('d', 6)))
  }

  it should "use the cheapest edge when a neighbor is listed more than once" in {
    val parallel = Map('a' -> List('b' -> 3, 'b' -> 7), 'b' -> Nil)
    dijkstra('a')(parallel)(_ => false)._1 should be(Map('a' -> 0, 'b' -> 3))
  }

  "aStar" should "agree with dijkstra when the heuristic is zero" in {
    aStar('a', 'd')(weighted)(_ => 0L) should be(Some(6L))
  }

  it should "accept a goal test instead of a goal state" in {
    aStar('a')(weighted)(_ => 0L)(n => n == 'b' || n == 'd') should be(Some(5L))
  }

  it should "find the shortest route around walls with a manhattan heuristic" in {
    val grid = """#######
                 |#S..#.#
                 |#.#.#.#
                 |#.#...#
                 |#.###E#
                 |#######""".stripMargin.toGrid
    val (start, end) = (grid.keyOf('S').get, grid.keyOf('E').get)
    def nf(p: Point) = p.neighbors.filter(grid.get(_).exists(_ != '#')).map(_ -> 1).toSet
    aStar(start, end)(nf)(_.manhattan(end).toLong) should be(Some(7L))
  }

  it should "return None when the goal can't be reached" in {
    aStar('a', 'e')(weighted)(_ => 0L) should be(None)
  }

  it should "take Long weights" in {
    aStar('a', 'd')(far)(_ => 0L) should be(Some(6000000000L))
  }

  "bestFirst" should "rebuild the path to the goal" in {
    val explored = bestFirst('a')(weighted)(_ => 0L)(_ == 'd')
    explored.found.map((node, _) => explored.pathTo(node)) should be(Some(List('a', 'c', 'b', 'd')))
  }

  "floodfill" should "fill only the region the start belongs to" in {
    val grid = "..#..\n..#..\n..#..".toGrid
    val left = floodfill(Point(0, 0), _.neighbors)(p => grid.get(p).contains('.'))
    left should be(Set(
      Point(0, 0),
      Point(1, 0),
      Point(0, 1),
      Point(1, 1),
      Point(0, 2),
      Point(1, 2)
    ))
  }

  it should "be empty when the start itself doesn't qualify" in {
    floodfill(0, line)(_ > 5) should be(Set.empty)
  }

  "tsort" should "put every dependency before what depends on it" in {
    val deps   = Map("app" -> List("lib", "util"), "lib" -> List("util"), "util" -> Nil)
    val sorted = tsort(deps.keys, deps)
    sorted.toSet should be(deps.keySet)
    for (node, ds) <- deps; d <- ds do sorted.indexOf(d) should be < sorted.indexOf(node)
  }

  "bronKerbosch" should "find all maximal cliques" in {
    val edges = List("ab", "ac", "bc", "cd", "de", "df", "ef")
    val adjacency = edges
      .flatMap(e => List(e.head -> e.last, e.last -> e.head))
      .groupMap(_._1)(_._2)
      .view
      .mapValues(_.toSet)
      .toMap
    bronKerbosch(adjacency) should be(Set(Set('a', 'b', 'c'), Set('c', 'd'), Set('d', 'e', 'f')))
  }
