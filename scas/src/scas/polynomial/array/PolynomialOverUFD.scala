package scas.polynomial.array

import scas.structure.Ring
import scas.structure.commutative.UniqueFactorizationDomain
import scala.reflect.ClassTag
import scas.power.offset.ArrayPowerProduct
import scas.polynomial.PolynomialOverUFDWithGB
import scas.polynomial.ArrayPolynomial
import ArrayPolynomial.Element

class PolynomialOverUFD[C : ClassTag, N : ClassTag](using UniqueFactorizationDomain[C], ArrayPowerProduct[N]) extends ArrayPolynomial[C, N] with PolynomialOverUFDWithGB[Element[C, N], C, Array[N]] with Ring.Conv[Element[C, N]] {
  def this(ring: UniqueFactorizationDomain[C], pp: ArrayPowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: PolynomialOverUFD[C, N] = this
}
