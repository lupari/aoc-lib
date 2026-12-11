package aoclib

import aoclib.Points.Point

object StringExtensions:
  extension (s: String)
    // Where each character is; meant for unique markers, since a repeated character
    // keeps only its last position
    def positionsOf(valid: Char => Boolean = _ => true): Map[Char, Point] =
      s.linesIterator.zipWithIndex.flatMap { case (line, y) =>
        line.zipWithIndex.collect { case (char, x) if valid(char) => char -> Point(x, y) }
      }.toMap
