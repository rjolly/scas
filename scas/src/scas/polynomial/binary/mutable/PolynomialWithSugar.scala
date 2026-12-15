package scas.polynomial.binary.mutable

import scala.compiletime.deferred
import scas.polynomial.PolynomialWithSugar.Element

trait PolynomialWithSugar[T, C] extends Polynomial[Element[T], C] with scas.polynomial.mutable.PolynomialWithSugar[T, C, Array[Int]] with scas.polynomial.binary.PolynomialWithSugar[T, C] {
  given factory: Polynomial[T, C] = deferred
}
