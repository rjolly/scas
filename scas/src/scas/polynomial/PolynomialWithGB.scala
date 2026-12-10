package scas.polynomial

import scas.power.PowerProduct
import PolynomialWithGB.{WithSugar, WithSignature}

trait PolynomialWithGB[T, C, M] extends PolynomialOverUFD[T, C, M] {
  extension (xs: List[T]) {
    def suggb(fussy: Boolean, tail: Boolean) = sugar.gb(xs)(fussy, tail)
    def siggb(fussy: Boolean, tail: Boolean) = signature(xs.size).gb(xs)(fussy, tail)
  }
  def sugar: PolynomialWithSugar[T, C, M] = new WithSugar(using this)
  def signature(dimension: Int): PolynomialWithSignature[T, C, M] = new WithSignature(dimension)(using this)
}

object PolynomialWithGB {
  class WithSugar[T, C, M](using PolynomialWithGB[T, C, M]) extends PolynomialWithSugar[T, C, M] {
    override given pp: PowerProduct[M] = factory.pp
  }
  class WithSignature[T, C, M](val dimension: Int)(using PolynomialWithGB[T, C, M]) extends PolynomialWithSignature[T, C, M] {
    override given pp: PowerProduct[M] = factory.pp
  }
}
