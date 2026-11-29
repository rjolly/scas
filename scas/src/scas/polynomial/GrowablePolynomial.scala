package scas.polynomial

import scala.compiletime.deferred
import scas.structure.Ring
import scas.power.growable.PowerProduct
import scas.variable.Variable

trait GrowablePolynomial[T, C, N] extends ConvertablePolynomial[T, C, N] {
  given pp: PowerProduct[N] = deferred
  def extend(variables: Variable*): Unit = pp.extend(variables*)

  extension (ring: Ring[C]) override def apply(s: T*): GrowablePolynomial[T, C, N] = {
    same(s*)
    this
  }
}
