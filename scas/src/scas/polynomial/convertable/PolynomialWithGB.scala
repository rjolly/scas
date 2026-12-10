package scas.polynomial.convertable

import scala.compiletime.deferred
import scas.power.{ConvertablePowerProduct as PowerProduct}

trait PolynomialWithGB[T, C, N] extends Polynomial[T, C, N] with scas.polynomial.PolynomialWithGB[T, C, Array[N]]
