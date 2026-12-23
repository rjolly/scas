package scas.polynomial.tree

import scas.power.PowerProduct
import scas.structure.commutative.Field
import scas.polynomial.PolynomialOverFieldWithGB
import scas.polynomial.TreePolynomial.Element
import PolynomialOverField.Conv

class PolynomialOverField[C : Field, M : PowerProduct] extends Conv[C, M] {
  given instance: PolynomialOverField[C, M] = this
}

object PolynomialOverField {
  trait Conv[C, M] extends Polynomial.Conv[C, M] with PolynomialOverFieldWithGB[Element[C, M], C, M]
}
