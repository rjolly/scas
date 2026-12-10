package scas.polynomial.binary

import scas.polynomial.gb.{GBEngine, GMEngine}
import scas.polynomial.{BinaryPolynomial, PolynomialWithGB}
import Polynomial.{WithSugar, WithSignature}

trait Polynomial[T, C] extends BinaryPolynomial[T, C] with PolynomialWithGB[T, C, Array[Int]] {
  extension (xs: List[T]) {
    override def gb(tail: Boolean) = new GBEngine(tail)(using pp.relaxed, this).gb(xs*)
    override def gm(tail: Boolean) = new GMEngine(tail)(using pp.relaxed, this).gb(xs*)
  }
  override def sugar = new WithSugar(using this)
  override def signature(dimension: Int) = new WithSignature(dimension)(using this)
}

object Polynomial {
  class WithSugar[T, C](using Polynomial[T, C]) extends PolynomialWithSugar[T, C]
  class WithSignature[T, C](val dimension: Int)(using Polynomial[T, C]) extends PolynomialWithSignature[T, C]
}
