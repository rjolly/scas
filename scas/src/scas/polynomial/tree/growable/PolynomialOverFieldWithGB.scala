package scas.polynomial.tree.growable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.growable.PowerProduct
import scas.structure.commutative.{Field, UniqueFactorizationDomain}
import scas.polynomial.tree.PolynomialWithGB.Element
import scas.polynomial.tree.convertable.PolynomialOverFieldWithGB.Impl

class PolynomialOverFieldWithGB[C, N : {Numeric, ClassTag}](using Field[C], PowerProduct[N]) extends Impl[C, N] with scas.polynomial.ufd.growable.PolynomialOverFieldWithGB[Element[C], C, N] with UniqueFactorizationDomain.Conv[Element[C][Array[N]]] {
  def this(ring: Field[C], pp: PowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: PolynomialOverFieldWithGB[C, N] = this
}
