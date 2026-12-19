package scas.residue.mutable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.{PowerProduct, Lexicographic}
import scas.power.degree.DegreeReverseLexicographic
import scas.variable.Variable
import scas.util.{Conversion, unary_~}
import scas.base.Boolean

object BooleanAlgebra {
  def apply[N : {Numeric, ClassTag}](pp: PowerProduct[Array[N]]) = new scas.residue.BooleanAlgebra(new scas.polynomial.tree.mutable.PolynomialOverField(using Boolean, pp))
  def apply[N : {Numeric, ClassTag}, S : Conversion[Variable]](degree: N)(s: S*) = new scas.residue.BooleanAlgebra(degree)(s.map(~_)*)
  inline def degreeReverse[N : {Numeric, ClassTag}, S : Conversion[Variable]](degree: N)(s: S*) = this(DegreeReverseLexicographic.inlined(degree)(s*))
  val binary = scas.residue.mutable.binary.BooleanAlgebra
}
