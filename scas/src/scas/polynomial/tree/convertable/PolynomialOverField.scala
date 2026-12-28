package scas.polynomial.tree.convertable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.structure.commutative.Field
import scas.power.{ConvertablePowerProduct as PowerProduct}
import scas.polynomial.{ConvertablePolynomial as Polynomial}
import scas.polynomial.TreePolynomial.Element
import scas.polynomial.tree.PolynomialOverField.Conv

class PolynomialOverField[C, N : {Numeric, ClassTag}](using Field[C], PowerProduct[N]) extends Conv[C, Array[N]] with Polynomial[Element[C, Array[N]], C, N] {
  def this(ring: Field[C], pp: PowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: PolynomialOverField[C, N] = this
  def newInstance(pp: PowerProduct[N]) = new PolynomialOverField(ring, pp)
}
