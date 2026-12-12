package scas.polynomial.tree

import scas.structure.Ring
import scas.power.PowerProduct
import scas.polynomial.TreePolynomial
import TreePolynomial.Element
import Polynomial.Conv

class Polynomial[C : Ring, M : PowerProduct] extends Conv[C, M] {
  given instance: Polynomial[C, M] = this
}

object Polynomial {
  trait Conv[C, M] extends TreePolynomial[C, M] with Ring.Conv[Element[C, M]]
}
