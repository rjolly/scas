package scas.polynomial.array

import scas.structure.Ring
import scas.structure.commutative.UniqueFactorizationDomain
import scala.reflect.ClassTag
import scas.power.offset.ArrayPowerProduct
import scas.polynomial.ArrayPolynomial
import ArrayPolynomial.Element

class PolynomialOverUFD[C : ClassTag, N : ClassTag](using UniqueFactorizationDomain[C], ArrayPowerProduct[N]) extends ArrayPolynomial[C, N] with scas.polynomial.PolynomialOverUFD[Element[C, N], C, Array[N]] with Ring.Conv[Element[C, N]] {
  given instance: PolynomialOverUFD[C, N] = this
}
