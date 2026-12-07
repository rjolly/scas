package scas.polynomial.tree

import scas.power.PowerProduct
import scas.structure.commutative.UniqueFactorizationDomain
import scas.polynomial.TreePolynomial
import PolynomialWithGB.{Conv, Element}

class PolynomialWithGB[C : UniqueFactorizationDomain, M : PowerProduct] extends Conv[C, M] {
  given instance: PolynomialWithGB[C, M] = this
}

object PolynomialWithGB {
  trait Conv[C, M] extends TreePolynomial[C, M] with scas.polynomial.ufd.PolynomialWithGB[Element[C], C, M] with UniqueFactorizationDomain.Conv[Element[C][M]] {
    def newInstance = [M] => (pp) => new PolynomialWithGB(using ring, pp)
  }

  type Element[C] = [M] =>> TreePolynomial.Element[C, M]
}
