package scas.polynomial.tree.growable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.growable.PowerProduct
import scas.structure.commutative.UniqueFactorizationDomain
import scas.polynomial.tree.MultivariatePolynomial.Element
import scas.polynomial.tree.PolynomialWithSubresGCD.Impl

class PolynomialWithSubresGCD[C, N : {Numeric, ClassTag}](using UniqueFactorizationDomain[C], PowerProduct[N]) extends Impl[C, N] with scas.polynomial.ufd.growable.PolynomialWithSubresGCD[Element[N], C, N] with UniqueFactorizationDomain.Conv[Element[N][C]] {
  def this(ring: UniqueFactorizationDomain[C], pp: PowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: PolynomialWithSubresGCD[C, N] = this
}
