package scas.polynomial.tree

import scas.power.PowerProduct
import scas.structure.commutative.{Field, UniqueFactorizationDomain}
import scas.polynomial.TreePolynomial
import PolynomialWithGB.Element
import PolynomialOverFieldWithGB.Conv

class PolynomialOverFieldWithGB[C : Field, M : PowerProduct] extends Conv[C, M] {
  given instance: PolynomialOverFieldWithGB[C, M] = this
}

object PolynomialOverFieldWithGB {
  trait Conv[C, M] extends TreePolynomial[C, M] with scas.polynomial.ufd.PolynomialOverFieldWithGB[Element[C], C, M] with UniqueFactorizationDomain.Conv[Element[C][M]] {
    def newInstance = [M] => (pp) => new PolynomialOverFieldWithGB(using ring, pp)
  }
}
