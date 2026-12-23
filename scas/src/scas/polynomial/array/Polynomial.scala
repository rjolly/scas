package scas.polynomial.array

import scas.structure.{Ring, Field}
import scas.structure.commutative.UniqueFactorizationDomain
import scala.reflect.ClassTag
import scas.power.offset.ArrayPowerProduct
import scas.polynomial.ArrayPolynomial
import ArrayPolynomial.Element
import Polynomial.Conv

class Polynomial[C : ClassTag, N : ClassTag](using Ring[C], ArrayPowerProduct[N]) extends Conv[C, N] {
  def this(ring: Ring[C], pp: ArrayPowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: Polynomial[C, N] = this
}

object Polynomial {
  trait Conv[C, N] extends ArrayPolynomial[C, N] with Ring.Conv[Element[C, N]]

  def apply[C : ClassTag, N : ClassTag](ring: UniqueFactorizationDomain[C], pp: ArrayPowerProduct[N]) = new PolynomialOverUFD(ring, pp)
  def apply[C : ClassTag, N : ClassTag](ring: Field[C], pp: ArrayPowerProduct[N]) = new PolynomialOverField(ring, pp)
}
