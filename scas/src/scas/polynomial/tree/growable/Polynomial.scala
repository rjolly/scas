package scas.polynomial.tree.growable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.growable.PowerProduct
import scas.power.ConvertablePowerProduct
import scas.structure.Ring
import scas.structure.commutative.UniqueFactorizationDomain
import scas.polynomial.TreePolynomial
import TreePolynomial.Element

class Polynomial[C, N : {Numeric, ClassTag}](using UniqueFactorizationDomain[C], PowerProduct[N]) extends TreePolynomial[C, Array[N]] with scas.polynomial.growable.PolynomialWithGB[Element[C, Array[N]], C, N] with Ring.Conv[Element[C, Array[N]]] {
  def this(ring: UniqueFactorizationDomain[C], pp: PowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: Polynomial[C, N] = this
  def newInstance(pp: ConvertablePowerProduct[N]) = new scas.polynomial.tree.convertable.Polynomial(ring, pp)
}
