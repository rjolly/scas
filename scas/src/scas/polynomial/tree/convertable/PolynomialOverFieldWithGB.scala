package scas.polynomial.tree.convertable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.{ConvertablePowerProduct as PowerProduct}
import scas.structure.commutative.{Field, UniqueFactorizationDomain}
import scas.polynomial.tree.PolynomialWithGB.Element
import PolynomialOverFieldWithGB.Impl

class PolynomialOverFieldWithGB[C, N : {Numeric, ClassTag}](using Field[C], PowerProduct[N]) extends Impl[C, N] with UniqueFactorizationDomain.Conv[Element[C][Array[N]]] {
  def this(ring: Field[C], pp: PowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: PolynomialOverFieldWithGB[C, N] = this
}

object PolynomialOverFieldWithGB {
  trait Impl[C, N : {Numeric, ClassTag}] extends scas.polynomial.tree.PolynomialOverFieldWithGB.Impl[C, Array[N]] with scas.polynomial.ufd.convertable.PolynomialOverFieldWithGB[Element[C], C, N] {
    def newInstance(pp: PowerProduct[N]) = new PolynomialOverFieldWithGB(ring, pp)
  }
}
