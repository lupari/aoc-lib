package aoclib

import scala.annotation.tailrec
import scala.collection.immutable.{Queue, SortedMap}

object Graphs:
  object dfs:
    // provides all nodes accessible from start, does not keep track of paths
    def apply[A](start: A)(nf: A => Iterable[A]): Iterable[A] =
      @tailrec
      def helper(stack: List[A], seen: Set[A]): Set[A] =
        stack match
          case h :: t if seen.contains(h) => helper(t, seen)
          case h :: t                     => helper(nf(h).filterNot(seen).toList ++ t, seen + h)
          case Nil                        => seen

      helper(List(start), Set.empty)

    // provides all accessible paths to an end node from start
    def search[A](start: A)(next: A => Seq[A])(goal: A => Boolean): Seq[Seq[A]] =
      def helper(p: A, path: Seq[A], visited: Set[A]): Seq[Seq[A]] =
        if goal(p) then Seq(path)
        else
          val neighbors = next(p).filterNot(visited.contains)
          neighbors.flatMap(n => helper(n, path :+ n, visited + n))

      helper(start, Seq(start), Set(start))

    // counts paths from start to goal using memoization (avoids OOM from path enumeration)
    def countPaths[A](start: A)(next: A => Iterable[A])(goal: A => Boolean): Long =
      import Search.memoize
      lazy val helper: A => Long = memoize { node =>
        if goal(node) then 1L else next(node).map(helper).sum
      }
      helper(start)

  object bfs:
    // all nodes reachable from start within maxDepth steps, with their distances
    def traverse[A](start: A, maxDepth: Int = Int.MaxValue)(nf: A => Iterable[A]): Map[A, Int] =
      traverseFrom(List(start), maxDepth)(nf)

    // all nodes reachable from any of the starts within maxDepth steps, with their distances
    // to the nearest start
    def traverseFrom[A](starts: Iterable[A], maxDepth: Int = Int.MaxValue)(
        nf: A => Iterable[A]
    ): Map[A, Int] =
      @tailrec
      def helper(seen: Map[A, Int], unseen: Map[A, Int], depth: Int): Map[A, Int] =
        val seen2 = seen ++ unseen
        if depth == maxDepth then seen2
        else
          val neighbors =
            for (node, cost) <- unseen; newNode <- nf(node) yield newNode -> (cost + 1)
          val unseen2 = neighbors.filterNot(n => seen2.contains(n._1))
          if unseen2.isEmpty then seen2 else helper(seen2, unseen2, depth + 1)

      helper(Map.empty, starts.map(_ -> 0).toMap, 0)

    def search[A](start: A)(nf: A => Iterable[A])(ef: A => Boolean): Option[(Int, List[A])] =
      // Reconstruct the path by backtracking from the end node
      @tailrec
      def buildPath(node: A, predecessors: Map[A, A], acc: List[A]): List[A] =
        predecessors.get(node) match
          case Some(prev) => buildPath(prev, predecessors, prev :: acc)
          case None       => acc

      @tailrec
      def helper(
          unseen: Queue[A],
          cost: Map[A, Int],
          predecessors: Map[A, A]
      ): Option[(Int, List[A])] =
        unseen.dequeueOption match
          case Some((h, _)) if ef(h) => Some(cost(h), buildPath(h, predecessors, List(h)))
          case Some((h, rest)) =>
            val neighbors = nf(h).filterNot(cost.contains).toList.distinct
            helper(
              rest.enqueueAll(neighbors),
              cost ++ neighbors.map(n => n -> (cost(h) + 1)),
              predecessors ++ neighbors.map(n => n -> h)
            )
          case None => None

      helper(Queue(start), Map(start -> 0), Map.empty)

  // What a best-first search found: the cheapest known cost to each node, how it was reached,
  // and the first node that satisfied the goal (if any). Costs are of the type of the weights.
  case class Explored[A, W](cost: Map[A, W], predecessors: Map[A, A], found: Option[(A, W)]):
    // Reconstruct the path by backtracking from the end node
    def pathTo(node: A): List[A] =
      @tailrec
      def helper(n: A, acc: List[A]): List[A] =
        predecessors.get(n) match
          case Some(prev) => helper(prev, prev :: acc)
          case None       => acc
      helper(node, List(node))

  // Shared by aStar and dijkstra: always expand the open node with the lowest cost + estimate.
  // The open set maps each priority to the nodes waiting at it. A node may be queued several
  // times; stale copies are skipped once the node is closed.
  // Edge weights may be of any integral type, such as Int or Long, and costs add up in that
  // type. Priorities (cost + estimate) are Longs.
  def bestFirst[A, W](start: A)(nf: A => Iterable[(A, W)])(hf: A => Long)(ef: A => Boolean)(using
      weight: Integral[W]
  ): Explored[A, W] =
    import weight.{mkNumericOps, mkOrderingOps}
    @tailrec
    def helper(
        open: SortedMap[Long, List[(A, W)]],
        cost: Map[A, W],
        predecessors: Map[A, A],
        closed: Set[A]
    ): Explored[A, W] =
      open.headOption match
        case None => Explored(cost, predecessors, None)
        case Some((priority, bucket)) =>
          bucket match
            case Nil => helper(open - priority, cost, predecessors, closed)
            case (node, c) :: rest =>
              val popped = if rest.isEmpty then open - priority else open.updated(priority, rest)
              if closed(node) then helper(popped, cost, predecessors, closed)
              else if ef(node) then Explored(cost, predecessors, Some(node -> c))
              else
                // A neighbor listed more than once counts with its cheapest edge
                val cheapest = nf(node).groupMapReduce(_._1)(_._2)(weight.min)
                val better = cheapest.toList.collect {
                  case (n, w) if cost.get(n).forall(c + w < _) => n -> (c + w)
                }
                val pushed = better.foldLeft(popped) { case (q, (n, nc)) =>
                  val p = nc.toLong + hf(n)
                  q.updated(p, (n, nc) :: q.getOrElse(p, Nil))
                }
                helper(
                  pushed,
                  cost ++ better,
                  predecessors ++ better.map((n, _) => n -> node),
                  closed + node
                )

    val zero = weight.zero
    helper(SortedMap(hf(start) -> List(start -> zero)), Map(start -> zero), Map.empty, Set.empty)

  // Weights may be of any integral type, such as Int or Long; the estimate and the cost are Longs
  object aStar:
    def apply[A, W: Integral](
        start: A,
        goal: A
    )(nf: A => Iterable[(A, W)])(hf: A => Long): Option[Long] =
      apply(start)(nf)(hf)(_ == goal)

    // for when the goal is a condition rather than a single known state
    def apply[A, W](start: A)(nf: A => Iterable[(A, W)])(hf: A => Long)(ef: A => Boolean)(using
        weight: Integral[W]
    ): Option[Long] =
      bestFirst(start)(nf)(hf)(ef).found.map((_, cost) => weight.toLong(cost))

  // Dijkstra is best-first search without an estimate. Weights may be of any integral type, such
  // as Int or Long, and costs are of the same type.
  object dijkstra:
    def apply[A, W: Integral](start: A)(nf: A => Iterable[(A, W)])(
        ef: A => Boolean
    ): (Map[A, W], Option[(A, W)]) =
      val explored = bestFirst(start)(nf)(_ => 0L)(ef)
      (explored.cost, explored.found)

    def search[A, W: Integral](start: A)(nf: A => Iterable[(A, W)])(
        ef: A => Boolean
    ): Option[(W, List[A])] =
      val explored = bestFirst(start)(nf)(_ => 0L)(ef)
      explored.found.map((n, c) => (c, explored.pathTo(n)))

  object floodfill:
    def apply[A](start: A, nf: A => Iterable[A])(ff: A => Boolean): Set[A] =
      if !ff(start) then Set.empty
      else
        @tailrec
        def helper(visited: Set[A], open: Queue[A]): Set[A] =
          open.dequeueOption match
            case Some((current, open)) =>
              val neighbors  = nf(current).filter(ff).toSet.filterNot(visited)
              val newVisited = visited ++ neighbors
              val newOpen    = open.enqueueAll(neighbors)
              helper(newVisited, newOpen)
            case None => visited
        helper(Set(start), Queue(start))

  object tsort:
    def apply[A](nodes: Iterable[A], graph: Map[A, Iterable[A]]): List[A] =
      def visit(node: A, visited: Set[A], sorted: List[A]): (Set[A], List[A]) =
        if visited.contains(node) then (visited, sorted)
        else
          val dependencies = graph.getOrElse(node, Nil)
          val (newVisited, newSorted) = dependencies.foldLeft((visited + node, sorted)) {
            case ((vis, sort), dep) => visit(dep, vis, sort)
          }
          (newVisited, node :: newSorted)
      nodes
        .foldLeft((Set.empty[A], List.empty[A])) { case ((visited, sorted), node) =>
          visit(node, visited, sorted)
        }
        ._2
        .reverse

  object bronKerbosch:
    def apply[A](adjacency: Map[A, Set[A]]): Set[Set[A]] =

      // Select a pivot from the union of P and X to minimize branching
      def selectPivot(P: Set[A], X: Set[A]): A =
        // Find the vertex in P ∪ X that has the most neighbors in P
        (P ++ X).maxBy(v => adjacency.getOrElse(v, Set()).intersect(P).size)

      def helper(R: Set[A], P: Set[A], X: Set[A], cliques: Set[Set[A]]): Set[Set[A]] =
        // If P and X are both empty, R is a maximal clique
        if P.isEmpty && X.isEmpty then cliques + R
        else
          // Select a pivot (to minimize branching)
          val pivot = selectPivot(P, X)

          // Try each candidate in P \ {pivot's neighbors}. Once tried, a vertex moves
          // from P to X so later branches don't rediscover the same cliques
          val candidates = P -- adjacency.getOrElse(pivot, Set.empty)
          val (_, _, found) = candidates.foldLeft((P, X, cliques)) { case ((p, x, acc), v) =>
            val near = adjacency.getOrElse(v, Set.empty)
            (p - v, x + v, helper(R + v, p.intersect(near), x.intersect(near), acc))
          }
          found

      helper(Set(), adjacency.keySet, Set(), Set())
