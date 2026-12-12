package scas.polynomial.list

import scas.power.PowerProduct
import scas.structure.commutative.UniqueFactorizationDomain
import scas.polynomial.ListPolynomial
import PolynomialWithGB.Element

class PolynomialWithGB[C : UniqueFactorizationDomain, M : PowerProduct] extends Polynomial.Conv[C, M] with scas.polynomial.ufd.PolynomialWithGB[Element[C], C, M] with UniqueFactorizationDomain.Conv[Element[C][M]] {
  given instance: PolynomialWithGB[C, M] = this
  def newInstance = [M] => (pp) => new PolynomialWithGB(using ring, pp)
}

object PolynomialWithGB {
  type Element[C] = [M] =>> ListPolynomial.Element[C, M]
}
