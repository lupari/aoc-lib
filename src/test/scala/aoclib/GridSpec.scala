package aoclib

import aoclib.GridExtensions.*
import aoclib.Points.Point
import aoclib.StringExtensions.*
import org.scalatest.*

class GridSpec extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  "toGrid" should "place characters by column and row" in {
    "ab\ncd".toGrid should be(
      Map(Point(0, 0) -> 'a', Point(1, 0) -> 'b', Point(0, 1) -> 'c', Point(1, 1) -> 'd')
    )
  }

  it should "give the same grid from a string and from its characters" in {
    "ab\ncd".toList.toGrid should be("ab\ncd".toGrid)
    "ab\ncd".toVector.toGrid should be("ab\ncd".toGrid)
  }

  "toIntGrid" should "read digits" in {
    "12\n34".toIntGrid(Point(1, 1)) should be(4)
    "12\n34".toList.toIntGrid should be("12\n34".toIntGrid)
  }

  "has" should "tell whether a point is on the grid" in {
    "ab\ncd".toGrid.has(Point(1, 1)) should be(true)
    "ab\ncd".toGrid.has(Point(2, 0)) should be(false)
  }

  "printGrid" should "print the rows, filling gaps with the default" in {
    val grid = Map(Point(0, 0) -> 'a', Point(2, 1) -> 'b')
    val out  = java.io.ByteArrayOutputStream()
    Console.withOut(out)(grid.printGrid('.', _.toUpper))
    out.toString.linesIterator.toList should be(List("A..", "..B"))
  }

  "keyOf" should "find where a value is" in {
    "ab\ncd".toGrid.keyOf('c') should be(Some(Point(0, 1)))
    "ab\ncd".toGrid.keyOf('z') should be(None)
  }

  "findAll" should "find horizontal runs matching a pattern" in {
    "XMAS.\n.XMAS".toGrid.findAll(4, "XMAS".r) should be(Set(Point(0, 0), Point(1, 1)))
  }

  "canvas" should "lay the grid out by rows" in {
    "ab\ncd".toGrid.canvas(' ')(identity).map(_.mkString).toList should be(List("ab", "cd"))
  }

  "positionsOf" should "give the position of each wanted character" in {
    " ^A\n<v>".positionsOf(!_.isWhitespace) should be(
      Map(
        '^' -> Point(1, 0),
        'A' -> Point(2, 0),
        '<' -> Point(0, 1),
        'v' -> Point(1, 1),
        '>' -> Point(2, 1)
      )
    )
  }

  it should "include every character by default" in {
    "a\n b".positionsOf() should be(Map('a' -> Point(0, 0), ' ' -> Point(0, 1), 'b' -> Point(1, 1)))
  }

  "Input" should "read a resource as a string, lines or grid" in {
    Input("sample.txt").asString should be("ab\ncd")
    Input("sample.txt").asList should be(List("ab", "cd"))
    Input("sample.txt").asGrid should be("ab\ncd".toGrid)
    Input("digits.txt").asIntGrid(Point(0, 1)) should be(3)
  }

  it should "drop line breaks at the end but keep other whitespace" in {
    Input("trailing.txt").asString should be("  a\r\nb")
    Input("trailing.txt").asList should be(List("  a", "b"))
  }
