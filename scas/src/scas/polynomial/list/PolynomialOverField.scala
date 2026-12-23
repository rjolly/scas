package scas.polynomial.list

import scas.structure.Field
import scas.power.PowerProduct
import scas.polynomial.PolynomialOverFieldWithGB
import scas.polynomial.ListPolynomial.Element

class PolynomialOverField[C : Field, M : PowerProduct] extends Polynomial.Conv[C, M] with PolynomialOverFieldWithGB[Element[C, M], C, M] {
  given instance: PolynomialOverField[C, M] = this
}
