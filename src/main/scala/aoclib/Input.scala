package aoclib

import aoclib.GridExtensions.*
import scala.io.Source
import scala.util.Using

case class Input(filename: String):
  private def read[A](f: Source => A): A =
    Using.resource(Source.fromResource(filename))(f)

  // Line breaks at the very end are dropped; anything else, like leading spaces, is kept
  def asString: String     = read(_.mkString).replaceAll("[\\r\\n]+$", "")
  def asList: List[String] = asString.linesIterator.toList
  def asGrid: Grid[Char]   = asString.toGrid
  def asIntGrid: Grid[Int] = asString.toIntGrid
