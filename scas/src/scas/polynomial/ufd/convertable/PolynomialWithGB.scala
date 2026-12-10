package scas.polynomial.ufd.convertable

import scas.power.{ConvertablePowerProduct as PowerProduct}

trait PolynomialWithGB[T[N], C, N] extends PolynomialOverUFD[T[Array[N]], C, N] with scas.polynomial.convertable.PolynomialWithGB[T, C, Array[N]] with scas.polynomial.ufd.PolynomialWithGB[T, C, Array[N]] {
  override def newInstance(pp: PowerProduct[N]): PolynomialWithGB[T, C, N]
}
