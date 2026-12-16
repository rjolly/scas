package scas.polynomial.mutable

import scas.util.{throws, checked}

trait PolynomialOverUFD[T, C, M] extends scas.polynomial.PolynomialOverUFD[T, C, M] with Polynomial[T, C, M] {
  extension (x: T) {
    override def _normalize = x._primitivePart._abs
    override def divideRight(c: C) = checked {
      modifiable(x)._divideRight(c)
    }
    def _divideRight(c: C): T throws UnsupportedOperationException = x.map(a => a / c)
    def _primitivePart: T throws UnsupportedOperationException = x._divideRight(content(x))
    override def _reduce(m: M, a: C, y: T, b: C, strict: Boolean) = {
      if strict then x._subtract(m, a / b, y) else {
        val c = ring.gcd(a, b)
        val gcd = if b.signum < 0 then -c else c
        val (a0, b0) = (a / gcd, b / gcd)
        x._multiplyRight(b0)._subtract(m, a0, y)
      }
    }
  }
}
