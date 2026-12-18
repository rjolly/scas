package scas.residue.growable

import scala.reflect.ClassTag
import scas.math.Numeric
import scas.polynomial.growable.PolynomialWithGB
import scas.power.growable.{PowerProduct, Lexicographic}
import scas.variable.Variable
import scas.base.{BigInteger, Boolean}
import BigInteger.given
import BooleanAlgebra.{Impl, Element}

open class BooleanAlgebra[N : {Numeric, ClassTag}](using PolynomialWithGB[Element[N], Boolean, N]) extends Impl[Element[N], N] {
  def this(pp: PowerProduct[N]) = this(using summon, summon, new scas.polynomial.tree.growable.PolynomialOverField(Boolean, pp))
  def this(degree: N)(variables: Variable*) = this(new Lexicographic(degree)(variables*))
}

object BooleanAlgebra {
  trait Impl[T, N] extends scas.residue.BooleanAlgebra.Impl[T, Array[N]] with Residue[T, Boolean, N] {
    override def extend(variables: Variable*): Unit = {
      super.extend(variables*)
      update(generators.drop(ring.pp.variables.length - variables.length).map(_.defining)*)
    }
  }

  type Element[N] = scas.residue.BooleanAlgebra.Element[Array[N]]
}
