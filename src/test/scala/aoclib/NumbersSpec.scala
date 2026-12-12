package aoclib

import aoclib.LinearSystem.{Equation, solve}
import aoclib.NumberExtensions.*
import org.scalatest.*

class NumbersSpec extends flatspec.AnyFlatSpec with matchers.should.Matchers:

  "Math" should "compute mean and median" in {
    Math.mean(Seq(1, 2, 3, 4)) should be(2.5)
    Math.median(Seq(5, 1, 3)) should be(3)
    Math.median(Seq(4, 1, 3, 2)) should be(2)
  }

  it should "sum arithmetic series" in {
    Math.arithmeticSeries(1, 10) should be(55)
    Math.arithmeticSeries(2, 10, step = 2) should be(30)
    Math.arithmeticSeries(5, 8, normalized = true) should be(6)
  }

  it should "compute gcd and lcm" in {
    Math.gcd(12, 18) should be(6L)
    Math.gcd(-12, 18) should be(6L)
    Math.lcm(4, 6) should be(12L)
  }

  it should "invert triangular numbers" in {
    Math.triangularRoot(10) should be(4L)
    Math.triangularRoot(14) should be(4L)
    Math.triangularRoot(15) should be(5L)
  }

  "/%" should "divide only when the division is exact" in {
    9 /% 3 should be(Some(3))
    10 /% 3 should be(None)
    12L /% 4L should be(Some(3L))
  }

  "%+" should "give a non-negative remainder" in {
    -1 %+ 5 should be(4)
    7 %+ 5 should be(2)
  }

  "Numbers" should "convert between hex, binary and decimal" in {
    Numbers.hex2bin('3') should be("0011")
    Numbers.hex2bin("A1") should be("10100001")
    Numbers.bin2dec("10100001") should be(161L)
    Numbers.leftPad(5, "7", ' ') should be("    7")
  }

  "Rational" should "stay in lowest terms" in {
    Rational(2, 4) should be(Rational(1, 2))
    Rational(1, -2).toString should be("-1/2")
    Rational(6, 3).toString should be("2")
  }

  it should "do exact arithmetic" in {
    Rational(1, 2) + Rational(1, 3) should be(Rational(5, 6))
    Rational(1, 2) - Rational(1, 3) should be(Rational(1, 6))
    Rational(2, 3) * Rational(3, 4) should be(Rational(1, 2))
    Rational(1, 2) / Rational(1, 4) should be(Rational(2))
    (Rational(1, 3) * Rational(3)).toInt should be(1)
  }

  it should "refuse zero denominators and non-whole toInt" in {
    an[IllegalArgumentException] should be thrownBy Rational(1, 0)
    an[IllegalArgumentException] should be thrownBy Rational(1, 2).toInt
  }

  "Equation" should "combine repeated terms and drop zero coefficients" in {
    Equation(5)("x" -> 1, "x" -> 2, "y" -> 0) should be(Equation(
      Map("x" -> Rational(3)),
      Rational(5)
    ))
  }

  it should "subtract term by term" in {
    // (x + 2y = 4) - (x + z = 1) gives 2y - z = 3
    Equation(4)("x" -> 1, "y" -> 2) - Equation(1)("x" -> 1, "z" -> 1) should be(
      Equation(3)("y" -> 2, "z" -> -1)
    )
  }

  "LinearSystem" should "solve a determined system" in {
    // x + y = 3, x - y = 1
    solve(Seq(Equation(3)("x" -> 1, "y" -> 1), Equation(1)("x" -> 1, "y" -> -1))) should be(
      Map("x" -> Rational(2), "y" -> Rational(1))
    )
  }

  it should "only report variables the equations pin down" in {
    // x + y = 3, z = 4
    solve(Seq(Equation(3)("x" -> 1, "y" -> 1), Equation(4)("z" -> 1))) should be(
      Map("z" -> Rational(4))
    )
  }

  it should "reject inconsistent equations" in {
    an[IllegalArgumentException] should be thrownBy
      solve(Seq(Equation(1)("x" -> 1), Equation(2)("x" -> 1)))
  }
