package scas.polynomial.tree.convertable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.{ConvertablePowerProduct as PowerProduct}
import scas.structure.Ring
import scas.polynomial.TreePolynomial
import TreePolynomial.Element

class Polynomial[C, N : {Numeric, ClassTag}](using Ring[C], PowerProduct[N]) extends TreePolynomial[C, Array[N]] with scas.polynomial.ConvertablePolynomial[Element[C, Array[N]], C, N] with Ring.Conv[Element[C, Array[N]]] {
  def this(ring: Ring[C], pp: PowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: Polynomial[C, N] = this
  def newInstance(pp: PowerProduct[N]) = new Polynomial(ring, pp)
}
