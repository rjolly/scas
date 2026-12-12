package scas.polynomial.mutable

import scas.util.throws

trait PolynomialOverField[T, C, M] extends scas.polynomial.PolynomialOverField[T, C, M] with Polynomial[T, C, M] {
  extension (x: T) {
    override def _reduce(m: M, a: C, y: T, b: C, strict: Boolean) = x._subtract(m, a / b, y)
  }
}
