package scas.polynomial.tree.convertable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.{ConvertablePowerProduct as PowerProduct}
import scas.structure.commutative.UniqueFactorizationDomain
import scas.polynomial.tree.PolynomialWithGB.Element
import PolynomialWithGB.Conv

class PolynomialWithGB[C, N : {Numeric, ClassTag}](using UniqueFactorizationDomain[C], PowerProduct[N]) extends Conv[C, N] {
  def this(ring: UniqueFactorizationDomain[C], pp: PowerProduct[N]) = this(using summon, summon, ring, pp)
  given instance: PolynomialWithGB[C, N] = this
}

object PolynomialWithGB {
  trait Conv[C, N : {Numeric, ClassTag}] extends scas.polynomial.tree.PolynomialWithGB.Conv[C, Array[N]] with scas.polynomial.ufd.convertable.PolynomialWithGB[Element[C], C, N] {
    def newInstance(pp: PowerProduct[N]) = new PolynomialWithGB(ring, pp)
  }
}
