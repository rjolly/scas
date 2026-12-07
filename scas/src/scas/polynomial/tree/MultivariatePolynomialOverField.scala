package scas.polynomial.tree

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.structure.commutative.Field
import scas.variable.Variable
import scas.power.{ConvertablePowerProduct as PowerProduct, Lexicographic}
import scas.polynomial.TreePolynomial
import MultivariatePolynomial.Element
import MultivariatePolynomialOverField.Conv

class MultivariatePolynomialOverField[C, N : {Numeric, ClassTag}](using Field[C], PowerProduct[N]) extends Conv[C, N] {
  def this(degree: N)(ring: Field[C])(variables: Variable*) = this(using summon, summon, ring, new Lexicographic(degree)(variables*))
  given instance: MultivariatePolynomialOverField[C, N] = this
}

object MultivariatePolynomialOverField {
  trait Conv[C, N : {Numeric as numeric, ClassTag}] extends PolynomialWithSubresGCD.Conv[C, N] with scas.polynomial.ufd.MultivariatePolynomialOverField[Element[N], C, N]
}
