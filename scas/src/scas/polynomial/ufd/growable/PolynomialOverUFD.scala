package scas.polynomial.ufd.growable

import scala.compiletime.deferred
import scas.power.growable.PowerProduct
import scas.polynomial.GrowablePolynomial
import scas.structure.commutative.UniqueFactorizationDomain

trait PolynomialOverUFD[T, C, N] extends scas.polynomial.ufd.convertable.PolynomialOverUFD[T, C, N] with GrowablePolynomial[T, C, N] {
  given pp: PowerProduct[N] = deferred

  extension (ring: UniqueFactorizationDomain[C]) override def apply(s: T*): PolynomialOverUFD[T, C, N] = {
    same(s*)
    this
  }
}
