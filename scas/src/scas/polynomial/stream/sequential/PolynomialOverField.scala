package scas.polynomial.stream.sequential

import scas.structure.Ring
import scas.structure.commutative.Field
import scas.power.PowerProduct
import scas.polynomial.sequential.StreamPolynomial
import scas.polynomial.StreamPolynomial.Element

class PolynomialOverField[C : Field, M : PowerProduct] extends StreamPolynomial[C, M] with scas.polynomial.PolynomialWithGB[Element[C, M], C, M] with scas.polynomial.PolynomialOverField[Element[C, M], C, M] with Ring.Conv[Element[C, M]] {
  given instance: PolynomialOverField[C, M] = this
}
