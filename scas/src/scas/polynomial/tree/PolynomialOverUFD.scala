package scas.polynomial.tree

import scas.structure.Ring
import scas.structure.commutative.UniqueFactorizationDomain
import scas.power.PowerProduct
import scas.polynomial.TreePolynomial
import TreePolynomial.Element

class PolynomialOverUFD[C : UniqueFactorizationDomain, M : PowerProduct] extends TreePolynomial[C, M] with scas.polynomial.PolynomialWithGB[Element[C, M], C, M] with scas.polynomial.PolynomialOverUFD[Element[C, M], C, M] with Ring.Conv[Element[C, M]] {
  given instance: PolynomialOverUFD[C, M] = this
}
