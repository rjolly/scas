package scas.polynomial.list

import scas.power.PowerProduct
import scas.structure.commutative.Field
import scas.polynomial.PolynomialOverFieldWithGB
import scas.polynomial.ListPolynomial.Element

class PolynomialOverField[C : Field, M : PowerProduct] extends Polynomial.Conv[C, M] with PolynomialOverFieldWithGB[Element[C, M], C, M] {
  given instance: PolynomialOverField[C, M] = this
}
