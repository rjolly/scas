package scas.polynomial.binary.mutable

import scas.util.{throws, tryCatch}

trait Polynomial[T, C] extends scas.polynomial.mutable.PolynomialOverField[T, C, Array[Int]] with scas.polynomial.binary.Polynomial[T, C]
 {
  extension (x: T) {
    override def subtract(m: Array[Int], y: T) = tryCatch {
      modifiable(x)._subtract(m, y)
    }
    def _subtract(m: Array[Int], c: C, y: T): T throws UnsupportedOperationException
    def _subtract(m: Array[Int], y: T): T throws UnsupportedOperationException = {
      y.iterator.foldLeft(x) { (l, r) =>
        l._subtract(m, ring.one, this(r))
      }
    }
  }
}
