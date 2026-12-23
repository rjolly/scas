package scas.polynomial.array

import scala.reflect.ClassTag
import scas.power.offset.ArrayPowerProduct
import scas.structure.commutative.UniqueFactorizationDomain
import scas.polynomial.PolynomialOverUFDWithGB
import scas.polynomial.ArrayPolynomial.Element

class PolynomialOverUFD[C : ClassTag, N : ClassTag](using UniqueFactorizationDomain[C], ArrayPowerProduct[N]) extends Polynomial.Conv[C, N] with PolynomialOverUFDWithGB[Element[C, N], C, Array[N]] {
  def this(ring: UniqueFactorizationDomain[C], pp: ArrayPowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: PolynomialOverUFD[C, N] = this
}
