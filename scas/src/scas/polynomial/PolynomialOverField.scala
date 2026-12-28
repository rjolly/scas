package scas.polynomial

import scala.compiletime.deferred
import scas.structure.commutative.Field
import scas.structure.Algebra

trait PolynomialOverField[T, C, M] extends PolynomialOverUFD[T, C, M] with Algebra[T, C] {
  given ring: Field[C] = deferred
  override def normalize(x: T, dummy: Boolean) = monic(x)
  def monic(x: T) = if x.isZero then zero else x%/ x.headCoefficient
  extension (x: T) {
    override def reduce(ys: T*) = super.reduce(x)(ys*)
    override def reduce(m: M, a: C, y: T, b: C, strict: Boolean) = x.subtract(m, a / b, y)
    override def divideRight(c: C) = super[Algebra].divideRight(x)(c)
  }
  extension (ring: Field[C]) def apply(s: T*) = {
    same(s*)
    this
  }
}
