package aoclib

object LinearSystem:

  // sum of coefficient * variable = rhs
  case class Equation[V](coeffs: Map[V, Rational], rhs: Rational):
    def *(k: Rational): Equation[V] = Equation(coeffs.view.mapValues(_ * k).toMap, rhs * k)
    def -(e: Equation[V]): Equation[V] =
      val diff = (coeffs.keySet ++ e.coeffs.keySet).map { v =>
        v -> (coeffs.getOrElse(v, Rational(0)) - e.coeffs.getOrElse(v, Rational(0)))
      }
      Equation(diff.filterNot(_._2.isZero).toMap, rhs - e.rhs)
    // remove variable v using a pivot equation where v has coefficient 1
    def eliminate(v: V, pivot: Equation[V]): Equation[V] =
      coeffs.get(v).fold(this)(c => this - pivot * c)

  object Equation:
    def apply[V](rhs: Int)(terms: (V, Int)*): Equation[V] =
      val coeffs = terms.groupMapReduce(_._1)(t => Rational(t._2))(_ + _)
      Equation(coeffs.filterNot(_._2.isZero), Rational(rhs))

  // Gauss-Jordan elimination: the values of all variables the equations pin down uniquely
  def solve[V](equations: Seq[Equation[V]]): Map[V, Rational] =
    val pivots = equations.foldLeft(Map.empty[V, Equation[V]]) { (pivots, equation) =>
      val reduced = pivots.foldLeft(equation) { case (e, (v, pivot)) => e.eliminate(v, pivot) }
      reduced.coeffs.headOption match
        case None =>
          require(reduced.rhs.isZero, "equations are inconsistent")
          pivots
        case Some((v, c)) =>
          val pivot = reduced * (Rational(1) / c)
          pivots.view.mapValues(_.eliminate(v, pivot)).toMap + (v -> pivot)
    }
    pivots.collect { case (v, e) if e.coeffs.keySet == Set(v) => v -> e.rhs }
