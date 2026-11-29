package scas.polynomial.tree.growable.convertable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.growable.convertable.PowerProduct
import scas.structure.commutative.{Field, UniqueFactorizationDomain}
import scas.polynomial.TreePolynomial
import scas.polynomial.tree.PolynomialWithGB.Element

class PolynomialOverFieldWithGB[C, N : {Numeric, ClassTag}](using Field[C], PowerProduct[N]) extends TreePolynomial[C, Array[N]] with scas.polynomial.ufd.growable.convertable.PolynomialOverFieldWithGB[Element[C], C, N] with UniqueFactorizationDomain.Conv[Element[C][Array[N]]] {
  def this(ring: Field[C], pp: PowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: PolynomialOverFieldWithGB[C, N] = this
  def newInstance = [M] => (pp) => new scas.polynomial.tree.PolynomialOverFieldWithGB(using ring, pp)
  def newInstance(pp: scas.power.convertable.PowerProduct[N]) = new scas.polynomial.tree.convertable.PolynomialOverFieldWithGB(ring, pp)
}
