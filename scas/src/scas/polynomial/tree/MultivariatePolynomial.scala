package scas.polynomial.tree

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.{ConvertablePowerProduct as PowerProduct, Lexicographic}
import scas.structure.commutative.{UniqueFactorizationDomain, Field}
import scas.variable.Variable
import scas.util.{Conversion, unary_~}
import scas.polynomial.TreePolynomial
import MultivariatePolynomial.{Conv, Element}

abstract class MultivariatePolynomial[C, N : {Numeric, ClassTag}](using UniqueFactorizationDomain[C], PowerProduct[N]) extends Conv[C, N] {
  def this(degree: N)(ring: UniqueFactorizationDomain[C])(variables: Variable*) = this(using summon, summon, ring, new Lexicographic(degree)(variables*))
  given instance: MultivariatePolynomial[C, N] = this
}

object MultivariatePolynomial {
  trait Conv[C, N] extends TreePolynomial[C, Array[N]] with scas.polynomial.ufd.MultivariatePolynomial[Element[N], C, N] with UniqueFactorizationDomain.Conv[Element[N][C]]

  def withSimpleGCD[C, N : {Numeric, ClassTag}, S : Conversion[Variable]](degree: N)(ring: UniqueFactorizationDomain[C])(s: S*) = new PolynomialWithSimpleGCD(degree)(ring)(s.map(~_)*)
  def withPrimitiveGCD[C, N : {Numeric, ClassTag}, S : Conversion[Variable]](degree: N)(ring: UniqueFactorizationDomain[C])(s: S*) = new PolynomialWithPrimitiveGCD(degree)(ring)(s.map(~_)*)
  def withSubresGCD[C, N : {Numeric, ClassTag}, S : Conversion[Variable]](degree: N)(ring: UniqueFactorizationDomain[C])(s: S*) = new PolynomialWithSubresGCD(degree)(ring)(s.map(~_)*)
  def apply[C, N : {Numeric, ClassTag}, S : Conversion[Variable]](degree: N)(ring: Field[C])(s: S*) = new MultivariatePolynomialOverField(degree)(ring)(s.map(~_)*)

  type Element[N] = [C] =>> TreePolynomial.Element[C, Array[N]]
}
