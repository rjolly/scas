package scas.polynomial.binary.mutable

import scala.compiletime.deferred
import scas.polynomial.binary.PolynomialWithSignature.Element

trait PolynomialWithSignature[T, C] extends Polynomial[Element[T], C] with scas.polynomial.mutable.PolynomialWithSignature[T, C, Array[Int]] with scas.polynomial.binary.PolynomialWithSignature[T, C] {
  given factory: Polynomial[T, C] = deferred
}
