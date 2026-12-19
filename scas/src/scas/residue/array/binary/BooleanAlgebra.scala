package scas.residue.array.binary

import scas.structure.BooleanRing
import scas.polynomial.binary.PolynomialWithGB
import scas.power.compact.offset.binary.{PowerProduct, Lexicographic}
import scas.power.compact.offset.degree.binary.DegreeReverseLexicographic
import scas.util.{Conversion, unary_~}
import scas.variable.Variable
import scas.base.Boolean
import scas.residue.binary.BooleanAlgebra.Impl
import BooleanAlgebra.{Conv, Element}

class BooleanAlgebra(using PolynomialWithGB[Element, Boolean]) extends Conv {
  def this(pp: PowerProduct) = this(using new scas.polynomial.array.binary.Polynomial(Boolean, pp))
  def this(variables: Variable*) = this(new Lexicographic(variables*))
  given instance: BooleanAlgebra = this
}

object BooleanAlgebra {
  def apply[S : Conversion[Variable]](s: S*) = new BooleanAlgebra(s.map(~_)*)
  def degreeReverse[S : Conversion[Variable]](s: S*) = new BooleanAlgebra(DegreeReverseLexicographic(s*))

  abstract class Conv(using PolynomialWithGB[Element, Boolean]) extends Impl[Element] with BooleanRing.Conv[Element] {
    def instance: Conv
  }

  type Element = scas.residue.array.BooleanAlgebra.Element[Int]
}
