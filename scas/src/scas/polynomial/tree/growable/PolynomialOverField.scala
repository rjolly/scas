package scas.polynomial.tree.growable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.growable.PowerProduct
import scas.power.ConvertablePowerProduct
import scas.structure.{Ring, Field}
import scas.polynomial.TreePolynomial
import TreePolynomial.Element

class PolynomialOverField[C, N : {Numeric, ClassTag}](using Field[C], PowerProduct[N]) extends TreePolynomial[C, Array[N]] with scas.polynomial.growable.PolynomialWithGB[Element[C, Array[N]], C, N] with scas.polynomial.PolynomialOverField[Element[C, Array[N]], C, Array[N]] with Ring.Conv[Element[C, Array[N]]] {
  def this(ring: Field[C], pp: PowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: PolynomialOverField[C, N] = this
  def newInstance(pp: ConvertablePowerProduct[N]) = new scas.polynomial.tree.convertable.PolynomialOverField(ring, pp)
}
