package scas.power.compact.degree

import scas.variable.Variable
import scas.util.{Conversion, unary_~}

open class DegreeReverseLexicographic(val shift: Int)(val variables: Variable*) extends ReversePowerProduct {
  def newInstance(shift: Int, variables: Variable*) = new DegreeReverseLexicographic(shift)(variables*)

  def compare(x: Array[Int], y: Array[Int]) = {
    if x.deg < y.deg then return -1
    if x.deg > y.deg then return 1
    var i = length - 1
    while i > 0 do {
      i -= 1
      if x(i) > y(i) then return -1
      if x(i) < y(i) then return 1
    }
    0
  }
}

object DegreeReverseLexicographic {
  def binary = scas.power.compact.degree.binary.DegreeReverseLexicographic
  def apply[S : Conversion[Variable]](shift: Int)(variables: S*) = new DegreeReverseLexicographic(shift)(variables.map(~_)*)
}
