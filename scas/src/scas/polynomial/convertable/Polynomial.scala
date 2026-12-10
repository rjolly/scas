package scas.polynomial.convertable

import scala.compiletime.deferred
import scas.power.{ConvertablePowerProduct as PowerProduct}

trait Polynomial[T, C, N] extends scas.polynomial.Polynomial[T, C, Array[N]] {
  given pp: PowerProduct[N] = deferred
  def newInstance(pp: PowerProduct[N]): Polynomial[T, C, N]
  extension (x: T) def convert(from: PowerProduct[N]) = x.map((s, a) => (s.convert(from), a)).sort
}
