package aoclib

import aoclib.Points.*
import org.scalatest.*

class PointsSpec extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  "Point" should "do vector arithmetic" in {
    Point(1, 2) + Point(3, 4) should be(Point(4, 6))
    Point(5, 7) - Point(2, 3) should be(Point(3, 4))
    -Point(1, -2) should be(Point(-1, 2))
    Point(2, -3) * 3 should be(Point(6, -9))
    Point(2, 3).cross(Point(4, 5)) should be(-2)
  }

  it should "step in named directions, by one or more" in {
    val p = Point(5, 5)
    (p.left(), p.right(2), p.above(), p.below(3)) should be(
      (Point(4, 5), Point(7, 5), Point(5, 4), Point(5, 8))
    )
    (p.upleft(), p.upright(), p.downleft(), p.downright(2)) should be(
      (Point(4, 4), Point(6, 4), Point(4, 6), Point(7, 7))
    )
    p.directions.map(_(1)).toSet should be(p.surroundings.toSet)
  }

  it should "compare componentwise" in {
    Point(1, 2) <= Point(1, 3) should be(true)
    Point(1, 2) <= Point(0, 3) should be(false)
    Point(1, 2) >= Point(1, 1) should be(true)
    // inside the box from the origin to the given corner
    Point(2, 3) <=> Point(4, 4) should be(true)
    Point(-1, 3) <=> Point(4, 4) should be(false)
    Point(5, 3) <=> Point(4, 4) should be(false)
  }

  it should "print as x,y" in {
    Point(3, -1).mkString should be("3,-1")
  }

  it should "measure manhattan and chessboard distances" in {
    Point(3, -4).manhattan() should be(7)
    Point(1, 1).manhattan(Point(4, 5)) should be(7)
    Point(1, 1) dist Point(4, 5) should be(4)
  }

  it should "list neighbours, corners and surroundings" in {
    Point(0, 0).neighbors.toSet should be(Point.neighbors.toSet)
    Point(5, 5).corners.toSet should be(Point.corners.map(_ + Point(5, 5)).toSet)
    Point(5, 5).surroundings should have size 8
  }

  it should "rotate clockwise on screen, where y grows downwards" in {
    Point.east.rotate(90) should be(Point.south)
    Point.east.rotate(180) should be(Point.west)
    Point.east.rotate(270) should be(Point.north)
    Point.east.rotate(-90) should be(Point.north)
    Point.east.rotate(360) should be(Point.east)
    an[IllegalArgumentException] should be thrownBy Point.east.rotate(45)
  }

  it should "name the direction to a point in line with it" in {
    Point(0, 0).directionTo(Point(0, -3)) should be(Some('N'))
    Point(0, 0).directionTo(Point(2, 0)) should be(Some('E'))
    Point(0, 0).directionTo(Point(0, 1)) should be(Some('S'))
    Point(0, 0).directionTo(Point(-5, 0)) should be(Some('W'))
    Point(0, 0).directionTo(Point(1, 1)) should be(None)
  }

  it should "map direction characters to unit steps" in {
    "N^U".map(Point.directions) should be(Seq.fill(3)(Point.north))
    "SvD".map(Point.directions) should be(Seq.fill(3)(Point.south))
    "E>R".map(Point.directions) should be(Seq.fill(3)(Point.east))
    "W<L".map(Point.directions) should be(Seq.fill(3)(Point.west))
  }

  "Line" should "list the points of horizontal, vertical and diagonal lines" in {
    Line(Point(0, 0), Point(3, 0)).points should be(Set(
      Point(0, 0),
      Point(1, 0),
      Point(2, 0),
      Point(3, 0)
    ))
    Line(Point(2, 2), Point(2, 0)).points should be(Set(Point(2, 2), Point(2, 1), Point(2, 0)))
    Line(Point(0, 0), Point(2, 2)).points should be(Set(Point(0, 0), Point(1, 1), Point(2, 2)))
  }

  it should "reject other slopes" in {
    an[IllegalArgumentException] should be thrownBy Line(Point(0, 0), Point(1, 2))
  }

  "Point3" should "give the squared distance" in {
    Point3(0, 0, 0).distanceSquared(Point3(1, 2, 3)) should be(14L)
  }

  "Dir" should "move forward in its direction" in {
    Dir(Point(0, 0), 'N').forward(2) should be(Dir(Point(0, -2), 'N'))
    Dir(Point(0, 0), 'R').forward() should be(Dir(Point(1, 0), 'R'))
    Dir(Point(0, 0), 'S').forward(3) should be(Dir(Point(0, 3), 'S'))
    Dir(Point(0, 0), 'D').forward() should be(Dir(Point(0, 1), 'D'))
    Dir(Point(0, 0), 'W').forward() should be(Dir(Point(-1, 0), 'W'))
    Dir(Point(0, 0), 'L').forward(2) should be(Dir(Point(-2, 0), 'L'))
    Dir(Point(0, 0), 'E').forward() should be(Dir(Point(1, 0), 'E'))
    Dir(Point(0, 0), 'U').forward() should be(Dir(Point(0, -1), 'U'))
  }

  it should "turn by degrees in both compass and URDL notation" in {
    Dir(Point(0, 0), 'N').turn(90).dir should be('E')
    Dir(Point(0, 0), 'N').turn(-90).dir should be('W')
    Dir(Point(0, 0), 'U').turn(180).dir should be('D')
    Dir(Point(0, 0), 'L').turn(270).dir should be('D')
    Dir(Point(1, 1), 'N').turn('W') should be(Dir(Point(1, 1), 'W'))
    an[IllegalArgumentException] should be thrownBy Dir(Point(0, 0), 'N').turn(45)
  }

  it should "turn and move with rotate" in {
    Dir(Point(0, 0), 'U').rotate(clockwise = true, n = 2) should be(Dir(Point(2, 0), 'R'))
    Dir(Point(0, 0), 'U').rotate('L') should be(Dir(Point(0, 0), 'L'))
    Dir(Point(0, 0), 'N').rotate() should be(Dir(Point(0, 0), 'E'))
  }

  "Box" should "iterate its points and check containment" in {
    val box = Box(Point(0, 0), Point(2, 1))
    box.iterator.toList should have size 6
    box.contains(Point(2, 1)) should be(true)
    box.contains(Point(2, 1), strict = true) should be(false)
    box.contains(Point(1, 1), strict = true) should be(false)
    Box(Point(0, 0), Point(2, 2)).contains(Point(1, 1), strict = true) should be(true)
  }
