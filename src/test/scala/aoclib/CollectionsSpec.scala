package aoclib

import aoclib.IteratorExtensions.*
import aoclib.MapExtensions.*
import aoclib.Search.*
import org.scalatest.*

class CollectionsSpec extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  "IteratorExtensions" should "unpack, pair and count" in {
    List(1, 2).unpack should be((1, 2))
    List(1, 2, 3).allPairs should be(Seq((1, 2), (1, 3), (2, 3)))
    List('a', 'b', 'a').groupCount should be(Map('a' -> 2L, 'b' -> 1L))
  }

  "addOrUpdate" should "append to sequences" in {
    Map('a' -> Seq(1)).addOrUpdate(Map('a' -> 2, 'b' -> 3)) should be(
      Map('a' -> Seq(1, 2), 'b' -> Seq(3))
    )
  }

  it should "add up numbers" in {
    Map('a' -> 1).addOrUpdate('a', 2).addOrUpdate('b', 5) should be(Map('a' -> 3, 'b' -> 5))
  }

  "binSearch" should "split at the shortest prefix the decision rejects" in {
    val (prefix, rest) = binSearch(1 to 10)(p => Option.when(p.sum <= 20)(p.sum))
    prefix should be(1 to 6)
    rest should be(7 to 10)
  }

  "UnionFind" should "join sets and find their representatives" in {
    val uf = UnionFind(Set(1, 2, 3, 4))
    uf.union(1, 2) should be(true)
    uf.union((3, 4)) should be(true)
    uf.union(2, 1) should be(false)
    uf.find(1) should be(uf.find(2))
    uf.find(1) should not be uf.find(3)
    uf.union(2, 4) should be(true)
    Set(1, 2, 3, 4).map(uf.find) should have size 1
  }

  it should "attach the shallower tree under the deeper one" in {
    val uf = UnionFind(Set(1, 2, 3))
    uf.union(1, 2)
    val root = uf.find(1)
    uf.union(3, 1) should be(true)
    uf.find(3) should be(root)
  }

  "memoize" should "compute each argument only once" in {
    var calls = 0
    val square = memoize { (n: Int) =>
      calls += 1; n * n
    }
    List(3, 3, 4, 3).map(square) should be(List(9, 9, 16, 9))
    calls should be(2)
  }

  "Cycles" should "find where a sequence starts repeating and how long the loop is" in {
    val f            = (x: Int) => (x * x + 1) % 255
    val (lambda, mu) = Cycles.brent(f, 3)
    // brute force: the first value seen twice starts the cycle
    val seq            = Iterator.iterate(3)(f).take(1000).toList
    val (repeat, seen) = seq.zipWithIndex.find((x, i) => seq.indexOf(x) != i).get
    mu should be(seq.indexOf(repeat))
    lambda should be(seen - mu)
    Cycles.cycle(f, 3) should be(seq.slice(mu, mu + lambda))
  }
