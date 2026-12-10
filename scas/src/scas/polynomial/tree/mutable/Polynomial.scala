package scas.polynomial.tree.mutable

import scas.structure.Ring
import scas.structure.commutative.UniqueFactorizationDomain
import scas.power.PowerProduct
import scas.polynomial.PolynomialWithGB
import scas.polynomial.mutable.TreePolynomial
import scas.polynomial.TreePolynomial.Element

class Polynomial[C : UniqueFactorizationDomain, M : PowerProduct] extends TreePolynomial[C, M] with PolynomialWithGB[Element[C, M], C, M] with Ring.Conv[Element[C, M]] {
  given instance: Polynomial[C, M] = this
}
