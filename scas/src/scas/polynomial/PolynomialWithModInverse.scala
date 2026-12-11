package scas.polynomial

import scas.structure.Field

trait PolynomialWithModInverse[T, C, M] extends PolynomialOverField[T, C, M] {
  extension (x: T) def modInverse(mods: T*): T

  extension (ring: Field[C]) override def apply(s: T*): PolynomialWithModInverse[T, C, M] = {
    same(s*)
    this
  }
}
