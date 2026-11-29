package scas.polynomial.tree.convertable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.convertable.PowerProduct
import scas.structure.commutative.UniqueFactorizationDomain
import scas.polynomial.TreePolynomial
import scas.polynomial.tree.PolynomialWithGB.Element

class PolynomialWithGB[C, N : {Numeric, ClassTag}](using UniqueFactorizationDomain[C], PowerProduct[N]) extends TreePolynomial[C, Array[N]] with scas.polynomial.ufd.convertable.PolynomialWithGB[Element[C], C, N] with UniqueFactorizationDomain.Conv[Element[C][Array[N]]] {
  def this(ring: UniqueFactorizationDomain[C], pp: PowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: PolynomialWithGB[C, N] = this
  def newInstance = [M] => (pp) => new scas.polynomial.tree.PolynomialWithGB(using ring, pp)
  def newInstance(pp: PowerProduct[N]) = new PolynomialWithGB(ring, pp)
}
