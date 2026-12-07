package scas.polynomial.tree

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.structure.commutative.UniqueFactorizationDomain
import scas.variable.Variable
import scas.power.{ConvertablePowerProduct as PowerProduct, Lexicographic}
import MultivariatePolynomial.Element
import PolynomialWithSubresGCD.Conv

class PolynomialWithSubresGCD[C, N : {Numeric, ClassTag}](using UniqueFactorizationDomain[C], PowerProduct[N]) extends Conv[C, N] {
  def this(degree: N)(ring: UniqueFactorizationDomain[C])(variables: Variable*) = this(using summon, summon, ring, new Lexicographic(degree)(variables*))
  given instance: PolynomialWithSubresGCD[C, N] = this
}

object PolynomialWithSubresGCD {
  trait Conv[C, N : {Numeric as numeric, ClassTag}] extends MultivariatePolynomial.Conv[C, N] with scas.polynomial.ufd.PolynomialWithSubresGCD[Element[N], C, N] {
    def newInstance = [C] => (ring, pp) => new PolynomialWithSubresGCD(numeric.zero)(ring)(pp.variables*)
  }
}
