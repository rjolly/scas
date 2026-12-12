package scas.polynomial.tree.binary

import scas.structure.{Ring, Field}
import scas.power.compact.binary.PowerProduct
import scas.polynomial.binary.TreePolynomial
import TreePolynomial.Element

class Polynomial[C : Field](using PowerProduct) extends TreePolynomial[C] with scas.polynomial.binary.PolynomialWithGB[Element[C], C] with Ring.Conv[Element[C]] {
  given instance: Polynomial[C] = this
}
