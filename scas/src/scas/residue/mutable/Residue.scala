package scas.residue.mutable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.power.{PowerProduct, Lexicographic}
import scas.power.degree.DegreeReverseLexicographic
import scas.structure.commutative.UniqueFactorizationDomain
import scas.util.{Conversion, unary_~}
import scas.variable.Variable
import scas.residue.Residue.Conv

object Residue {
  def apply[C, N : {Numeric, ClassTag}](ring: UniqueFactorizationDomain[C])(pp: PowerProduct[Array[N]]) = new Conv(new scas.polynomial.tree.mutable.PolynomialOverUFD(using ring, pp))
  def apply[C, N : {Numeric, ClassTag}, S : Conversion[Variable]](degree: N)(ring: UniqueFactorizationDomain[C])(s: S*) = new Conv(degree)(ring)(s.map(~_)*)
  inline def inlined[C, N : {Numeric, ClassTag}, S : Conversion[Variable]](degree: N)(ring: UniqueFactorizationDomain[C])(s: S*) = this(ring)(Lexicographic.inlined(degree)(s*))
  inline def degreeReverse[C, N : {Numeric, ClassTag}, S : Conversion[Variable]](degree: N)(ring: UniqueFactorizationDomain[C])(s: S*) = this(ring)(DegreeReverseLexicographic.inlined(degree)(s*))
}
