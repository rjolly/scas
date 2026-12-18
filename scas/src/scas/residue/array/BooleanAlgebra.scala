package scas.residue.array

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.structure.BooleanRing
import scas.polynomial.PolynomialWithGB
import scas.power.offset.{ArrayPowerProduct, Lexicographic}
import scas.power.offset.degree.DegreeReverseLexicographic
import scas.util.{Conversion, unary_~}
import scas.variable.Variable
import scas.base.Boolean
import scas.residue.BooleanAlgebra.Impl
import BooleanAlgebra.{Conv, Element}

class BooleanAlgebra[N : {Numeric, ClassTag}](using PolynomialWithGB[Element[N], Boolean, Array[N]]) extends Conv[N] {
  def this(pp: ArrayPowerProduct[N]) = this(using summon, summon, new scas.polynomial.array.PolynomialOverField(Boolean, pp))
  def this(degree: N)(variables: Variable*) = this(new Lexicographic(degree)(variables*))
  given instance: BooleanAlgebra[N] = this
}

object BooleanAlgebra {
  def apply[N : {Numeric, ClassTag}, S : Conversion[Variable]](degree: N)(s: S*) = new BooleanAlgebra(degree)(s.map(~_)*)
  inline def degreeReverse[N : {Numeric, ClassTag}, S : Conversion[Variable]](degree: N)(s: S*) = new BooleanAlgebra(DegreeReverseLexicographic.inlined(degree)(s*))
  def binary = scas.residue.array.binary.BooleanAlgebra

  abstract class Conv[N : {Numeric, ClassTag}](using PolynomialWithGB[Element[N], Boolean, Array[N]]) extends Impl[Element[N], Array[N]] with BooleanRing.Conv[Element[N]] {
    def instance: Conv[N]
  }

  type Element[N] = scas.polynomial.ArrayPolynomial.Element[Boolean, N]
}
