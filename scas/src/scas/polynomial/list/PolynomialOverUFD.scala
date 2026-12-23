package scas.polynomial.list

import scas.power.PowerProduct
import scas.structure.commutative.UniqueFactorizationDomain
import scas.polynomial.PolynomialOverUFDWithGB
import scas.polynomial.ListPolynomial.Element

class PolynomialOverUFD[C : UniqueFactorizationDomain, M : PowerProduct] extends Polynomial.Conv[C, M] with PolynomialOverUFDWithGB[Element[C, M], C, M] {
  given instance: PolynomialOverUFD[C, M] = this
}
