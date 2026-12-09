package scas.polynomial.mutable

import scas.power.PowerProduct
import Polynomial.{WithSugar, WithSignature}

trait Polynomial[T, C, M] extends scas.polynomial.ImmutablePolynomial[T, C, M] {
  def unmodifiable(x: T): T
  def modifiable(x: T): T
  extension (x: T) {
    final override def subtract(y: T) = unmodifiable(super.subtract(modifiable(x))(y))

    final override def multiplyAndAdd(y: T, z: T) = unmodifiable(super.multiplyAndAdd(modifiable(x))(y, z))

    final override def reduce(ys: T*) = unmodifiable(super.reduce(modifiable(x))(ys*))

    final override def tailReduce(ys: T*) = unmodifiable(super.tailReduce(modifiable(x))(ys*))

    final override def reduceCompletely(tail: Boolean, ys: T*) = unmodifiable(super.reduceCompletely(modifiable(x))(tail, ys*))

    final override def remainder(ys: T*) = unmodifiable(super.remainder(modifiable(x))(ys*))

    final override def subtract(m: M, a: C, y: T, b: C) = unmodifiable(super.subtract(modifiable(x))(m, a, y, b))
  }
  override def sugar = new WithSugar(using this)
  override def signature(dimension: Int) = new WithSignature(dimension)(using this)
}

object Polynomial {
  class WithSugar[T, C, M](using Polynomial[T, C, M]) extends PolynomialWithSugar[T, C, M] {
    override given pp: PowerProduct[M] = factory.pp
  }
  class WithSignature[T, C, M](val dimension: Int)(using Polynomial[T, C, M]) extends PolynomialWithSignature[T, C, M] {
    override given pp: PowerProduct[M] = factory.pp
  }
}
