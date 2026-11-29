package scas.power.compact.binary

import scas.variable.Variable
import scas.util.{Conversion, unary_~}

class Lexicographic(variables: Variable*) extends scas.power.compact.Lexicographic(0)(variables*) with PowerProduct

object Lexicographic {
  def apply[S : Conversion[Variable]](variables: S*) = new Lexicographic(variables.map(~_)*)
}
