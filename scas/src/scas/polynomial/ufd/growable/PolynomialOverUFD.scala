package scas.polynomial.ufd.growable

import scala.compiletime.deferred
import scas.power.growable.PowerProduct
import scas.polynomial.growable.Polynomial
import scas.structure.commutative.UniqueFactorizationDomain

trait PolynomialOverUFD[T, C, N] extends scas.polynomial.ufd.convertable.PolynomialOverUFD[T, C, N] with Polynomial[T, C, N] {
  given pp: PowerProduct[N] = deferred

  extension (ring: UniqueFactorizationDomain[C]) override def apply(s: T*): PolynomialOverUFD[T, C, N] = {
    same(s*)
    this
  }
}
