package scas.polynomial.tree

import scas.power.PowerProduct
import scas.structure.commutative.{Field, UniqueFactorizationDomain}
import scas.polynomial.TreePolynomial
import PolynomialWithGB.Element
import PolynomialOverFieldWithGB.Impl

class PolynomialOverFieldWithGB[C : Field, M : PowerProduct] extends Impl[C, M] with UniqueFactorizationDomain.Conv[Element[C][M]] {
  given instance: PolynomialOverFieldWithGB[C, M] = this
}

object PolynomialOverFieldWithGB {
  trait Impl[C, M] extends TreePolynomial[C, M] with scas.polynomial.ufd.PolynomialOverFieldWithGB[Element[C], C, M] {
    def newInstance = [M] => (pp) => new PolynomialOverFieldWithGB(using ring, pp)
  }
}
