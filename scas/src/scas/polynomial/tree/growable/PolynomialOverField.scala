package scas.polynomial.tree.growable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.growable.PowerProduct
import scas.power.ConvertablePowerProduct
import scas.structure.commutative.Field
import scas.polynomial.TreePolynomial.Element
import scas.polynomial.tree.PolynomialOverField.Conv

class PolynomialOverField[C, N : {Numeric, ClassTag}](using Field[C], PowerProduct[N]) extends Conv[C, Array[N]] with scas.polynomial.growable.PolynomialWithGB[Element[C, Array[N]], C, N] {
  def this(ring: Field[C], pp: PowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: PolynomialOverField[C, N] = this
  def newInstance(pp: ConvertablePowerProduct[N]) = new scas.polynomial.tree.convertable.PolynomialOverField(ring, pp)
}
