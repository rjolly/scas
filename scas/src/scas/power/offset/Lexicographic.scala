package scas.power.offset

import scala.annotation.nowarn
import scala.reflect.ClassTag
import scas.math.Numeric
import scas.variable.Variable
import scas.util.{Conversion, unary_~}

class Lexicographic[N : {Numeric, ClassTag}](degree: N)(val variables: Variable*) extends ArrayPowerProduct[N] {
  def newInstance(variables: Variable*) = new Lexicographic(degree)(variables*)

  def compare(x: Array[N], n: Int, y: Array[N], m: Int) = {
    val k = n * length
    val l = m * length
    var i = nbvars + k
    var j = nbvars + l
    while i > k do {
      i -= 1
      j -= 1
      if x(i) < y(j) then return -1
      if x(i) > y(j) then return 1
    }
    0
  }
}

object Lexicographic {
  def degreeReverse = scas.power.offset.degree.DegreeReverseLexicographic
  @nowarn("msg=New anonymous class definition will be duplicated at each inline site") inline def inlined[N : {Numeric, ClassTag}, S : Conversion[Variable]](degree: N)(variables: S*): Lexicographic[N] = new Lexicographic(degree)(variables.map(~_)*) {
    override def compare(x: Array[N], n: Int, y: Array[N], m: Int) = {
      val k = n * length
      val l = m * length
      var i = nbvars + k
      var j = nbvars + l
      while i > k do {
        i -= 1
        j -= 1
        if x(i) < y(j) then return -1
        if x(i) > y(j) then return 1
      }
      0
    }
    override def multiply(x: Array[N], n: Int, y: Array[N], z: Array[N]) = {
      val k = n * length
      var i = 0
      while i < nbvars do {
        z(i + k) = x(i + k) + y(i)
        i += 1
      }
      z
    }
  }
}
