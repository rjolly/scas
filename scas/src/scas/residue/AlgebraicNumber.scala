package scas.residue

import scala.compiletime.deferred
import scala.reflect.ClassTag
import scas.math.Numeric
import scas.polynomial.tree.PolynomialWithGB.Element
import scas.polynomial.ufd.{PolynomialOverFieldWithGB as PolynomialOverField}
import scas.polynomial.tree.PolynomialOverFieldWithGB
import scas.power.{ArrayPowerProduct, Lexicographic}
import scas.structure.commutative.Field
import scas.base.BigInteger.given
import scas.variable.Variable
import AlgebraicNumber.Conv

class AlgebraicNumber[C, N : {Numeric, ClassTag}](using PolynomialOverField[Element[C], C, Array[N]])(s: Element[C][Array[N]]*) extends Conv[C, N] {
  given instance: AlgebraicNumber[C, N] = this
  update(s*)
}

object AlgebraicNumber {
  def galoisField = GaloisField
  def growable = scas.residue.growable.AlgebraicNumber

  trait Impl[T[M], C, M] extends Residue.Impl[T[M], C, M] with Field[T[M]] {
    given ring: PolynomialOverField[T, C, M] = deferred
    def variables = ring.pp.variables
    def generator(a: Variable, c: T[M] => T[M]): T[M] = {
      assert (variables.contains(a))
      generator(variables.indexOf(a))
    }
    def factorize(x: T[M]) = ring.factorize(x)
    extension (x: T[M]) {
      override def nthrt(n: Int, m: Int) = if m % n == 0 then x \ (m / n) else x.nthrt(n, false) \ m
      def nthrt(n: Int, dummy: Boolean): T[M] = generator(this.nthrt(x, n), s => x - s \ n)
    }
    def nthrt(x: T[M], n: Int) = if n == 2 then Variable.sqrt(x) else Variable.pow(x, inverse(n))
    def solve(equ: T[M], x: T[M], n: Int) = {
      val s = ring.coefficients(equ)(x)
      generator(Variable.solve(equ, x, fromInt(n)), s => equ.substitute(x, s))
    }
    def inverse(x: T[M]) = x.modInverse(mods*)

    extension (ring: PolynomialOverField[T, C, M]) def apply(s: T[M]*) = {
      same(s*)
      this
    }
  }

  abstract class Conv[C, N : {Numeric, ClassTag}](using PolynomialOverField[Element[C], C, Array[N]]) extends Impl[Element[C], C, Array[N]] with Field.Conv[Element[C][Array[N]]] {
    def this(ring: Field[C])(pp: ArrayPowerProduct[N]) = this(using summon, summon, new PolynomialOverFieldWithGB(using ring, pp))
    def this(degree: N)(ring: Field[C])(variables: Variable*) = this(ring)(new Lexicographic(degree)(variables*))
    def instance: Conv[C, N]
  }
}
