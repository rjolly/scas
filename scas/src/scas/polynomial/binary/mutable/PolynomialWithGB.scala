package scas.polynomial.binary.mutable

import PolynomialWithGB.{WithSugar, WithSignature}

trait PolynomialWithGB[T, C] extends Polynomial[T, C] with scas.polynomial.binary.PolynomialWithGB[T, C] with scas.polynomial.mutable.PolynomialWithGB[T, C, Array[Int]] {
  override def sugar = new WithSugar(using this)
  override def signature(dimension: Int) = new WithSignature(dimension)(using this)
}

object PolynomialWithGB {
  class WithSugar[T, C](using Polynomial[T, C]) extends scas.polynomial.binary.PolynomialWithSugar[T, C] with scas.polynomial.mutable.PolynomialWithSugar[T, C, Array[Int]] {
    override given factory: Polynomial[T, C] = summon
  }
  class WithSignature[T, C](val dimension: Int)(using Polynomial[T, C]) extends scas.polynomial.binary.PolynomialWithSignature[T, C] with scas.polynomial.mutable.PolynomialWithSignature[T, C, Array[Int]] {
    override given factory: Polynomial[T, C] = summon
  }
}
