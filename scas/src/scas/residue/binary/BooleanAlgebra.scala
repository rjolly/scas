package scas.residue.binary

import scas.structure.BooleanRing
import scas.polynomial.binary.PolynomialWithGB
import scas.power.compact.binary.{PowerProduct, Lexicographic}
import scas.power.compact.degree.DegreeReverseLexicographic
import scas.util.{Conversion, unary_~}
import scas.variable.Variable
import scas.base.Boolean
import BooleanAlgebra.{Conv, Element}

class BooleanAlgebra(using PolynomialWithGB[Element, Boolean]) extends Conv {
  def this(pp: PowerProduct) = this(using new scas.polynomial.tree.binary.mutable.Polynomial(using Boolean, pp))
  def this(variables: Variable*) = this(new Lexicographic(variables*))
  given instance: BooleanAlgebra = this
}

object BooleanAlgebra {
  def apply[S : Conversion[Variable]](s: S*) = new BooleanAlgebra(s.map(~_)*)
  def degreeReverse[S : Conversion[Variable]](s: S*) = new BooleanAlgebra(DegreeReverseLexicographic.binary(s*))

  trait Impl[T] extends scas.residue.BooleanAlgebra.Impl[T, Array[Int]] with Residue[T, Boolean] {
    extension (x: T) {
      override def defining = ring.defining(x)
    }
  }

  abstract class Conv(using PolynomialWithGB[Element, Boolean]) extends Impl[Element] with BooleanRing.Conv[Element] {
    def instance: Conv
  }

  type Element = scas.residue.BooleanAlgebra.Element[Array[Int]]
}
