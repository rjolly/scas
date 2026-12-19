package scas.residue.mutable.binary

import scas.polynomial.binary.PolynomialWithGB
import scas.power.compact.binary.{PowerProduct, Lexicographic}
import scas.power.compact.degree.binary.DegreeReverseLexicographic
import scas.util.{Conversion, unary_~}
import scas.variable.Variable
import scas.base.Boolean

object BooleanAlgebra {
  def apply(pp: PowerProduct) = new scas.residue.binary.BooleanAlgebra(using new scas.polynomial.tree.binary.mutable.Polynomial(using Boolean, pp))
  def apply[S : Conversion[Variable]](s: S*) = new scas.residue.binary.BooleanAlgebra(s.map(~_)*)
  def degreeReverse[S : Conversion[Variable]](s: S*) = this(DegreeReverseLexicographic(s*))
}
