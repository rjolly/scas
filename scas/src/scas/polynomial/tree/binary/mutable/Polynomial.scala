package scas.polynomial.tree.binary.mutable

import scas.structure.{Ring, Field}
import scas.power.compact.binary.PowerProduct
import scas.polynomial.binary.mutable.TreePolynomial
import scas.polynomial.binary.TreePolynomial.Element

class Polynomial[C : Field](using PowerProduct) extends TreePolynomial[C] with scas.polynomial.binary.mutable.PolynomialWithGB[Element[C], C] with Ring.Conv[Element[C]] {
  given instance: Polynomial[C] = this
}
