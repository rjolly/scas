package scas.polynomial.mutable

import scas.util.throws

trait PolynomialOverField[T, C, M] extends scas.polynomial.PolynomialOverField[T, C, M] with Polynomial[T, C, M] {
  extension (x: T) {
    override def _normalize = x._monic._abs
    def _monic: T throws UnsupportedOperationException = if x.isZero then zero else x._divideRight(x.headCoefficient)
    def _divideRight(c: C): T throws UnsupportedOperationException = x._multiplyRight(ring.inverse(c))
    override def _reduce(m: M, a: C, y: T, b: C, strict: Boolean) = x._subtract(m, a / b, y)
  }
}
