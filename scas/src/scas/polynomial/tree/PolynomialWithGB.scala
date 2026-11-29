package scas.polynomial.tree

import scas.power.PowerProduct
import scas.structure.commutative.UniqueFactorizationDomain
import scas.polynomial.TreePolynomial
import PolynomialWithGB.{Impl, Element}

class PolynomialWithGB[C : UniqueFactorizationDomain, M : PowerProduct] extends Impl[C, M] with UniqueFactorizationDomain.Conv[Element[C][M]] {
  given instance: PolynomialWithGB[C, M] = this
}

object PolynomialWithGB {
  trait Impl[C, M] extends TreePolynomial[C, M] with scas.polynomial.ufd.PolynomialWithGB[Element[C], C, M] {
    def newInstance = [M] => (pp) => new PolynomialWithGB(using ring, pp)
  }

  type Element[C] = [M] =>> TreePolynomial.Element[C, M]
}
