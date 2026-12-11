package scas.polynomial.tree.growable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.growable.PowerProduct
import scas.structure.commutative.UniqueFactorizationDomain
import scas.polynomial.tree.PolynomialWithGB.Element
import scas.polynomial.tree.convertable.PolynomialWithGB.Conv

class PolynomialWithGB[C, N : {Numeric, ClassTag}](using UniqueFactorizationDomain[C], PowerProduct[N]) extends Conv[C, N] with scas.polynomial.ufd.growable.PolynomialWithGB[Element[C], C, N] with scas.polynomial.growable.PolynomialWithGB[Element[C][Array[N]], C, N] {
  def this(ring: UniqueFactorizationDomain[C], pp: PowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: PolynomialWithGB[C, N] = this
}
