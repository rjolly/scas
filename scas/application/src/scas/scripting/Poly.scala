package scas.scripting

import scas.power.growable.Lexicographic
import scas.polynomial.tree.growable.PolynomialWithSubresGCD
import scas.polynomial.TreePolynomial.Element
import scas.variable.Variable
import scas.base.BigInteger

type Poly = Element[BigInteger, Array[Int]]

object Poly {
  def apply(variables: Variable*) = new PolynomialWithSubresGCD(BigInteger, new Lexicographic(0)(variables*))
}
