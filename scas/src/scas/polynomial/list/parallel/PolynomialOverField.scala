package scas.polynomial.list.parallel

import scas.power.PowerProduct
import scas.structure.commutative.Field
import scas.polynomial.PolynomialWithGB
import scas.polynomial.ListPolynomial.Element

class PolynomialOverField[C : Field, M : PowerProduct] extends Polynomial.Conv[C, M] with PolynomialWithGB[Element[C, M], C, M] with scas.polynomial.PolynomialOverField[Element[C, M], C, M] {
  given instance: PolynomialOverField[C, M] = this
}
