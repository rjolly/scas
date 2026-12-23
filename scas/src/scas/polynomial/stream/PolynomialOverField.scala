package scas.polynomial.stream

import scas.structure.Ring
import scas.structure.commutative.Field
import scas.power.PowerProduct
import scas.polynomial.PolynomialOverFieldWithGB
import scas.polynomial.StreamPolynomial
import StreamPolynomial.Element

class PolynomialOverField[C : Field, M : PowerProduct] extends StreamPolynomial[C, M] with PolynomialOverFieldWithGB[Element[C, M], C, M] with Ring.Conv[Element[C, M]] {
  given instance: PolynomialOverField[C, M] = this
}
