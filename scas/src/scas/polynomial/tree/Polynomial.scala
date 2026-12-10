package scas.polynomial.tree

import scas.structure.Ring
import scas.structure.commutative.UniqueFactorizationDomain
import scas.power.PowerProduct
import scas.polynomial.{TreePolynomial, PolynomialWithGB}
import TreePolynomial.Element

class Polynomial[C : UniqueFactorizationDomain, M : PowerProduct] extends TreePolynomial[C, M] with PolynomialWithGB[Element[C, M], C, M] with Ring.Conv[Element[C, M]] {
  given instance: Polynomial[C, M] = this
}
