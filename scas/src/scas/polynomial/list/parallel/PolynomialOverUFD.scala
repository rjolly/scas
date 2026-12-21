package scas.polynomial.list.parallel

import scas.power.PowerProduct
import scas.structure.commutative.UniqueFactorizationDomain
import scas.polynomial.PolynomialWithGB
import scas.polynomial.ListPolynomial.Element

class PolynomialOverUFD[C : UniqueFactorizationDomain, M : PowerProduct] extends Polynomial.Conv[C, M] with PolynomialWithGB[Element[C, M], C, M] with scas.polynomial.PolynomialOverUFD[Element[C, M], C, M] {
  given instance: PolynomialOverUFD[C, M] = this
}
