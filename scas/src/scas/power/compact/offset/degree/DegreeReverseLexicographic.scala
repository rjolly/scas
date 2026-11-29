package scas.power.compact.offset.degree

import scas.variable.Variable
import scas.util.{Conversion, unary_~}

open class DegreeReverseLexicographic(val shift: Int)(val variables: Variable*) extends PowerProduct with scas.power.compact.degree.ReversePowerProduct {
  def newInstance(shift: Int, variables: Variable*) = new DegreeReverseLexicographic(shift)(variables*)

  def compare(x: Array[Int], n: Int, y: Array[Int], m: Int) = {
    if x.deg(n) < y.deg(m) then return -1
    if x.deg(n) > y.deg(m) then return 1
    val k = n * length
    val l = m * length
    var i = length - 1 + k
    var j = length - 1 + l
    while i > 0 do {
      i -= 1
      j -= 1
      if x(i) > y(j) then return -1
      if x(i) < y(j) then return 1
    }
    0
  }
}

object DegreeReverseLexicographic {
  def binary = scas.power.compact.offset.degree.binary.DegreeReverseLexicographic
  def apply[S : Conversion[Variable]](shift: Int)(variables: S*) = new DegreeReverseLexicographic(shift)(variables.map(~_)*)
}
