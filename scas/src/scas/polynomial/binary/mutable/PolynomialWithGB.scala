package scas.polynomial.binary.mutable

import PolynomialWithGB.{WithSugar, WithSignature}

trait PolynomialWithGB[T, C] extends Polynomial[T, C] with scas.polynomial.mutable.PolynomialOverFieldWithGB[T, C, Array[Int]] with scas.polynomial.binary.PolynomialWithGB[T, C] {
  override def sugar = new WithSugar(using this)
  override def signature(dimension: Int) = new WithSignature(dimension)(using this)
}

object PolynomialWithGB {
  class WithSugar[T, C](using Polynomial[T, C]) extends PolynomialWithSugar[T, C]
  class WithSignature[T, C](val dimension: Int)(using Polynomial[T, C]) extends PolynomialWithSignature[T, C]
}
