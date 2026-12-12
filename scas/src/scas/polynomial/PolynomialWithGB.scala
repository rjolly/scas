package scas.polynomial

import scas.structure.Ring
import scas.power.PowerProduct
import scas.polynomial.gb.{GBEngine, GMEngine}
import PolynomialWithGB.{WithSugar, WithSignature}

trait PolynomialWithGB[T, C, M] extends Polynomial[T, C, M] {
  extension (xs: List[T]) {
    def gb: List[T] = xs.gb(false)
    def gb(tail: Boolean) = new GBEngine(tail)(this).gb(xs*)
    def gm(tail: Boolean) = new GMEngine(tail)(this).gb(xs*)
    def suggb(fussy: Boolean, tail: Boolean) = sugar.gb(xs)(fussy, tail)
    def siggb(fussy: Boolean, tail: Boolean) = signature(xs.size).gb(xs)(fussy, tail)
    def reduce(dummy: Boolean): List[T] = xs.reduce(xs*)
    def reduce(ys: T*): List[T] = xs.map { x =>
      normalize(x.tailReduce(ys*))
    }
  }
  def gb(xs: T*) = xs.toList.gb
  def sugar: PolynomialWithSugar[T, C, M] = new WithSugar(using this)
  def signature(dimension: Int): PolynomialWithSignature[T, C, M] = new WithSignature(dimension)(using this)
}

object PolynomialWithGB {
  class WithSugar[T, C, M](using Polynomial[T, C, M]) extends PolynomialWithSugar[T, C, M] {
    override given ring: Ring[C] = factory.ring
    override given pp: PowerProduct[M] = factory.pp
  }
  class WithSignature[T, C, M](val dimension: Int)(using Polynomial[T, C, M]) extends PolynomialWithSignature[T, C, M] {
    override given ring: Ring[C] = factory.ring
    override given pp: PowerProduct[M] = factory.pp
  }
}
