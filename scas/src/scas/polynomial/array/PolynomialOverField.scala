package scas.polynomial.array

import scas.structure.Ring
import scas.structure.commutative.Field
import scala.reflect.ClassTag
import scas.power.offset.ArrayPowerProduct
import scas.polynomial.ArrayPolynomial
import ArrayPolynomial.Element

class PolynomialOverField[C : ClassTag, N : ClassTag](using Field[C], ArrayPowerProduct[N]) extends ArrayPolynomial[C, N] with scas.polynomial.PolynomialWithGB[Element[C, N], C, Array[N]] with scas.polynomial.PolynomialOverField[Element[C, N], C, Array[N]] with Ring.Conv[Element[C, N]] {
  def this(ring: Field[C], pp: ArrayPowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: PolynomialOverField[C, N] = this
}
