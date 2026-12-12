package scas.polynomial.tree.mutable

import scas.structure.commutative.UniqueFactorizationDomain
import scas.power.PowerProduct
import scas.polynomial.mutable.PolynomialWithGB
import scas.polynomial.TreePolynomial.Element

class PolynomialOverUFD[C : UniqueFactorizationDomain, M : PowerProduct] extends Polynomial.Conv[C, M] with PolynomialWithGB[Element[C, M], C, M] with scas.polynomial.mutable.PolynomialOverUFD[Element[C, M], C, M] {
  given instance: PolynomialOverUFD[C, M] = this
}
