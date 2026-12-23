package scas.polynomial.tree

import scas.structure.commutative.UniqueFactorizationDomain
import scas.power.PowerProduct
import scas.polynomial.PolynomialOverUFDWithGB
import scas.polynomial.TreePolynomial.Element

class PolynomialOverUFD[C : UniqueFactorizationDomain, M : PowerProduct] extends Polynomial.Conv[C, M] with PolynomialOverUFDWithGB[Element[C, M], C, M] {
  given instance: PolynomialOverUFD[C, M] = this
}
