package scas.polynomial.ufd.convertable

import scas.power.{ConvertablePowerProduct as PowerProduct}
import scas.structure.commutative.UniqueFactorizationDomain

trait PolynomialWithGB[T[N], C, N] extends PolynomialOverUFD[T[Array[N]], C, N] with scas.polynomial.ufd.PolynomialWithGB[T, C, Array[N]] {
  override def newInstance(pp: PowerProduct[N]): PolynomialWithGB[T, C, N]

  extension (ring: UniqueFactorizationDomain[C]) override def apply(s: T[Array[N]]*): PolynomialWithGB[T, C, N] = {
    same(s*)
    this
  }
}
