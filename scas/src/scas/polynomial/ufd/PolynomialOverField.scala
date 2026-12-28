package scas.polynomial.ufd

import scala.compiletime.deferred
import scas.structure.commutative.Field

trait PolynomialOverField[T, C, M] extends PolynomialOverUFD[T, C, M] with scas.polynomial.PolynomialOverField[T, C, M] {
  given ring: Field[C] = deferred
  extension (ring: Field[C]) override def apply(s: T*): PolynomialOverField[T, C, M] = {
    same(s*)
    this
  }
}
