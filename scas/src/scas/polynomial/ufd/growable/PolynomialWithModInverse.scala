package scas.polynomial.ufd.growable

import scas.structure.commutative.Field

trait PolynomialWithModInverse[T, C, N] extends PolynomialOverUFD[T, C, N] with scas.polynomial.ufd.convertable.PolynomialWithModInverse[T, C, N] {
  extension (ring: Field[C]) override def apply(s: T*): PolynomialWithModInverse[T, C, N] = {
    same(s*)
    this
  }
}
