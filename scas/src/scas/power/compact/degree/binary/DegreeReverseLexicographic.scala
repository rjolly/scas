package scas.power.compact.degree.binary

import scas.variable.Variable
import scas.util.{Conversion, unary_~}

class DegreeReverseLexicographic(variables: Variable*) extends scas.power.compact.degree.DegreeReverseLexicographic(0)(variables*) with PowerProduct

object DegreeReverseLexicographic {
  def apply[S : Conversion[Variable]](variables: S*) = new DegreeReverseLexicographic(variables.map(~_)*)
}
