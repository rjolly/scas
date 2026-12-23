package scas.polynomial.array

import scala.reflect.ClassTag
import scas.structure.commutative.Field
import scas.power.offset.ArrayPowerProduct
import scas.polynomial.PolynomialOverFieldWithGB
import scas.polynomial.ArrayPolynomial.Element

class PolynomialOverField[C : ClassTag, N : ClassTag](using Field[C], ArrayPowerProduct[N]) extends Polynomial.Conv[C, N] with PolynomialOverFieldWithGB[Element[C, N], C, Array[N]] {
  def this(ring: Field[C], pp: ArrayPowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: PolynomialOverField[C, N] = this
}
