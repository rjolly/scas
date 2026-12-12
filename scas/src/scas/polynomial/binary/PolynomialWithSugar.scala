package scas.polynomial.binary

import scala.compiletime.deferred
import scas.structure.Field
import scas.polynomial.gb.SugarEngine
import scas.power.compact.binary.PowerProduct
import scas.polynomial.PolynomialWithSugar.Element

trait PolynomialWithSugar[T, C] extends scas.polynomial.PolynomialWithSugar[T, C, Array[Int]] with Polynomial[Element[T], C] {
  given factory: Polynomial[T, C] = deferred
  override given ring: Field[C] = factory.ring
  override given pp: PowerProduct = factory.pp
  extension (xs: List[Element[T]]) override def gb(fussy: Boolean, tail: Boolean) = new SugarEngine(fussy, tail)(using pp.relaxed, this).gb(xs*)
}
