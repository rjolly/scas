package scas.polynomial.tree

import scas.structure.Field
import scas.power.PowerProduct
import scas.polynomial.PolynomialWithGB
import scas.polynomial.TreePolynomial.Element

class PolynomialOverField[C : Field, M : PowerProduct] extends Polynomial.Conv[C, M] with PolynomialWithGB[Element[C, M], C, M] with scas.polynomial.PolynomialOverField[Element[C, M], C, M] {
  given instance: PolynomialOverField[C, M] = this
}
