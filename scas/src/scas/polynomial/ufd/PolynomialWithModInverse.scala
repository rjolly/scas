package scas.polynomial.ufd

trait PolynomialWithModInverse[T, C, M] extends PolynomialOverField[T, C, M] {
  extension (x: T) def modInverse(mods: T*): T
}
