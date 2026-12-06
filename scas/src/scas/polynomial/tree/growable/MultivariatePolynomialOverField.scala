package scas.polynomial.tree.growable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.growable.PowerProduct
import scas.structure.commutative.{Field, UniqueFactorizationDomain}
import scas.polynomial.tree.MultivariatePolynomial.Element
import scas.polynomial.tree.MultivariatePolynomialOverField.Impl

class MultivariatePolynomialOverField[C, N : {Numeric, ClassTag}](using Field[C], PowerProduct[N]) extends Impl[C, N] with scas.polynomial.ufd.growable.MultivariatePolynomialOverField[Element[N], C, N] with UniqueFactorizationDomain.Conv[Element[N][C]] {
  def this(ring: Field[C], pp: PowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: MultivariatePolynomialOverField[C, N] = this
}
