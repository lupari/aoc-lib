package aoclib

object Points:

  case class Point(x: Int, y: Int):
    def +(p: Point): Point           = Point(x + p.x, y + p.y)
    def -(p: Point): Point           = Point(x - p.x, y - p.y)
    def unary_- : Point              = Point(-x, -y)
    def *(n: Int): Point             = Point(x * n, y * n)
    def <=(p: Point): Boolean        = x <= p.x && y <= p.y
    def >=(p: Point): Boolean        = x >= p.x && y >= p.y
    def <=>(p: Point): Boolean       = x >= 0 && y >= 0 && this <= p
    def cross(p: Point): Int         = x * p.y - y * p.x
    def left(n: Int = 1): Point      = Point(x - n, y)
    def right(n: Int = 1): Point     = Point(x + n, y)
    def below(n: Int = 1): Point     = Point(x, y + n)
    def above(n: Int = 1): Point     = Point(x, y - n)
    def upright(n: Int = 1): Point   = Point(x + n, y - n)
    def downright(n: Int = 1): Point = Point(x + n, y + n)
    def upleft(n: Int = 1): Point    = Point(x - n, y - n)
    def downleft(n: Int = 1): Point  = Point(x - n, y + n)
    def directions: Seq[Int => Point] =
      Seq(left, right, below, above, upright, downright, upleft, downleft)
    def neighbors: List[Point] =
      List(Point(x, y - 1), Point(x + 1, y), Point(x, y + 1), Point(x - 1, y))
    def corners: List[Point] =
      List(Point(x - 1, y - 1), Point(x - 1, y + 1), Point(x + 1, y - 1), Point(x + 1, y + 1))
    def surroundings: List[Point] = neighbors ++ corners
    def rotate(deg: Int): Point = // clockwise on screen (y grows downwards), like Dir.turn
      require(deg % 90 == 0, s"rotation must be a multiple of 90 degrees, got $deg")
      java.lang.Math.floorMod(deg, 360) match
        case 90  => Point(-y, x)
        case 180 => Point(-x, -y)
        case 270 => Point(y, -x)
        case _   => this
    def manhattan(p: Point = Point.zero): Int = (p.x - x).abs + (p.y - y).abs
    infix def dist(p: Point): Int             = (x - p.x).abs max (y - p.y).abs
    def directionTo(other: Point): Option[Char] =
      other match
        case Point(x2, y2) if x2 == x && y2 < y => Some('N')
        case Point(x2, y2) if x2 == x && y2 > y => Some('S')
        case Point(x2, y2) if y2 == y && x2 < x => Some('W')
        case Point(x2, y2) if y2 == y && x2 > x => Some('E')
        case _                                  => None
    def mkString = s"$x,$y"

  case class Line(p: Point, q: Point):
    private val delta = q - p
    require(
      delta.x == 0 || delta.y == 0 || delta.x.abs == delta.y.abs,
      s"line must be horizontal, vertical or diagonal: $p -> $q"
    )
    def points: Set[Point] =
      val step = Point(delta.x.sign, delta.y.sign)
      (0 to (p dist q)).map(p + step * _).toSet

  case class Point3(x: Int, y: Int, z: Int):
    def distanceSquared(other: Point3): Long =
      val dx = (other.x - x).toLong
      val dy = (other.y - y).toLong
      val dz = (other.z - z).toLong
      dx * dx + dy * dy + dz * dz

  object Point:
    val zero: Point = Point(0, 0)

    // y grows downwards
    val north: Point = Point(0, -1)
    val east: Point  = Point(1, 0)
    val south: Point = Point(0, 1)
    val west: Point  = Point(-1, 0)

    val neighbors: List[Point]    = List(north, east, south, west)
    val corners: List[Point]      = List(Point(1, 1), Point(-1, 1), Point(1, -1), Point(-1, -1))
    val surroundings: List[Point] = neighbors ++ corners
    val directions: Map[Char, Point] =
      ("E>R".map(_ -> east) ++ "W<L".map(_ -> west) ++ "N^U".map(_ -> north) ++ "SvD".map(
        _ -> south
      )).toMap

  case class Dir(p: Point, dir: Char):
    def forward(n: Int = 1): Dir = dir match
      case 'U' | 'N' => copy(p = p.copy(y = p.y - n))
      case 'D' | 'S' => copy(p = p.copy(y = p.y + n))
      case 'L' | 'W' => copy(p = p.copy(x = p.x - n))
      case 'R' | 'E' => copy(p = p.copy(x = p.x + n))

    def rotate(clockwise: Boolean = true, n: Int = 0): Dir = // turn and move
      turn(if clockwise then 90 else -90).forward(n)

    def rotate(d: Char): Dir = rotate(d == 'R')
    def turn(d: Char): Dir   = copy(dir = d)
    def turn(degrees: Int): Dir =
      require(degrees % 90 == 0, s"turn must be a multiple of 90 degrees, got $degrees")
      val dirs = if "NESW".contains(dir) then "NESW" else "URDL"
      val i    = dirs.indexOf(dir) + degrees / 90
      copy(dir = dirs(java.lang.Math.floorMod(i, dirs.length)))

  case class Box(min: Point, max: Point):
    def iterator: Iterator[Point] =
      for
        x <- (min.x to max.x).iterator
        y <- (min.y to max.y).iterator
      yield Point(x, y)

    def contains(p: Point, strict: Boolean = false): Boolean =
      if strict then
        min.x < p.x && p.x < max.x && min.y < p.y && p.y < max.y
      else
        min.x <= p.x && p.x <= max.x && min.y <= p.y && p.y <= max.y
