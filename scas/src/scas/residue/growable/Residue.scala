package scas.residue.growable

import scala.compiletime.deferred
import scas.variable.Variable
import scas.polynomial.{GrowablePolynomial as Polynomial}

trait Residue[T, C, N] extends scas.residue.Residue.Impl[T, C, Array[N]] {
  given ring: Polynomial[T, C, N] = deferred
  def extend(variables: Variable*): Unit = {
    ring.extend(variables*)
  }

  extension (ring: Polynomial[T, C, N]) def apply(s: T*) = {
    same(s*)
    this
  }
}
