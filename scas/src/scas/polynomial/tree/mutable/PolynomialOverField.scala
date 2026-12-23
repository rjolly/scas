package scas.polynomial.tree.mutable

import scas.structure.Field
import scas.power.PowerProduct
import scas.polynomial.mutable.PolynomialOverFieldWithGB
import scas.polynomial.TreePolynomial.Element

class PolynomialOverField[C : Field, M : PowerProduct] extends Polynomial.Conv[C, M] with PolynomialOverFieldWithGB[Element[C, M], C, M] {
  given instance: PolynomialOverField[C, M] = this
}
