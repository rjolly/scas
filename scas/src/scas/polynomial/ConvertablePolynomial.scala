package scas.polynomial

import scala.compiletime.deferred
import scas.power.{ConvertablePowerProduct as PowerProduct}

trait ConvertablePolynomial[T, C, N] extends Polynomial[T, C, Array[N]] {
  given pp: PowerProduct[N] = deferred
  def newInstance(pp: PowerProduct[N]): ConvertablePolynomial[T, C, N]
  extension (x: T) def convert(from: PowerProduct[N]) = this(x.toSeq.map((s, a) => (s.convert(from), a)).sortBy((s, _) => s)(using pp.reverse)*)
}
