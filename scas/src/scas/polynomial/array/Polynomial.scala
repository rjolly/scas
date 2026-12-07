package scas.polynomial.array

import scas.structure.Ring
import scala.reflect.ClassTag
import scas.power.offset.ArrayPowerProduct
import scas.polynomial.ArrayPolynomial
import ArrayPolynomial.Element

class Polynomial[C : ClassTag, N : ClassTag](using Ring[C], ArrayPowerProduct[N]) extends ArrayPolynomial[C, N] with Ring.Conv[Element[C, N]] {
  def this(ring: Ring[C], pp: ArrayPowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: Polynomial[C, N] = this
}
