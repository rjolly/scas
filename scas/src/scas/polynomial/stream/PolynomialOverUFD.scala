package scas.polynomial.stream

import scas.power.PowerProduct
import scas.structure.commutative.UniqueFactorizationDomain
import scas.polynomial.PolynomialOverUFDWithGB
import scas.polynomial.StreamPolynomial.Element

class PolynomialOverUFD[C : UniqueFactorizationDomain, M : PowerProduct] extends Polynomial.Conv[C, M] with PolynomialOverUFDWithGB[Element[C, M], C, M] {
  given instance: PolynomialOverUFD[C, M] = this
}
