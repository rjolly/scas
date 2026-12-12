package scas.polynomial.tree

import scas.structure.Ring
import scas.power.PowerProduct
import scas.polynomial.TreePolynomial.Element

open class SolvablePolynomial[C : Ring, M : PowerProduct] extends Polynomial.Conv[C, M] with scas.polynomial.SolvablePolynomial[Element[C, M], C, M] {
  given instance: SolvablePolynomial[C, M] = this
}
