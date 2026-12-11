package aoclib

// Exact fraction, always stored in lowest terms with a positive denominator
case class Rational private (num: BigInt, den: BigInt):
  def +(r: Rational): Rational = Rational(num * r.den + r.num * den, den * r.den)
  def -(r: Rational): Rational = Rational(num * r.den - r.num * den, den * r.den)
  def *(r: Rational): Rational = Rational(num * r.num, den * r.den)
  def /(r: Rational): Rational = Rational(num * r.den, den * r.num)
  def isZero: Boolean          = num == 0
  def isWhole: Boolean         = den == 1
  def toInt: Int =
    require(isWhole, s"$this is not a whole number")
    num.toInt
  override def toString: String = if isWhole then s"$num" else s"$num/$den"

object Rational:
  def apply(num: BigInt, den: BigInt = 1): Rational =
    require(den != 0, "denominator must not be zero")
    val g = num.gcd(den) * den.signum
    new Rational(num / g, den / g)
