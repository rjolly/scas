package scas.polynomial.tree.binary

import scas.structure.Ring
import scas.structure.commutative.UniqueFactorizationDomain
import scas.power.compact.binary.PowerProduct
import scas.polynomial.binary.TreePolynomial
import TreePolynomial.Element

class Polynomial[C : UniqueFactorizationDomain](using PowerProduct) extends TreePolynomial[C] with Ring.Conv[Element[C]] {
  given instance: Polynomial[C] = this
}
