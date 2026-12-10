package lib

import lib.GridExtensions.*
import scala.io.Source
import scala.util.Using

case class Input(filename: String):
  private def read[A](f: Source => A): A =
    Using.resource(Source.fromResource(filename))(f)

  def asString: String     = read(_.mkString)
  def asList: List[String] = read(_.getLines.toList)
  def asGrid: Grid[Char]   = asString.toGrid
  def asIntGrid: Grid[Int] = asString.toIntGrid
