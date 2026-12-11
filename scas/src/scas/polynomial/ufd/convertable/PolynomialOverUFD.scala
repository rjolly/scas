package scas.polynomial.ufd.convertable

import scala.compiletime.deferred
import scas.power.{ConvertablePowerProduct as PowerProduct}
import scas.polynomial.{ConvertablePolynomial as Polynomial}
import scas.structure.commutative.UniqueFactorizationDomain

trait PolynomialOverUFD[T, C, N] extends scas.polynomial.ufd.PolynomialOverUFD[T, C, Array[N]] with Polynomial[T, C, N] {
  given pp: PowerProduct[N] = deferred

  extension (ring: UniqueFactorizationDomain[C]) override def apply(s: T*): PolynomialOverUFD[T, C, N] = {
    same(s*)
    this
  }
}
