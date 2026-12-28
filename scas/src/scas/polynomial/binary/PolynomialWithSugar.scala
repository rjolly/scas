package scas.polynomial.binary

import scala.compiletime.deferred
import scas.structure.commutative.Field
import scas.polynomial.gb.SugarEngine
import scas.power.compact.binary.PowerProduct
import scas.polynomial.PolynomialWithSugar.Element

trait PolynomialWithSugar[T, C] extends Polynomial[Element[T], C] with scas.polynomial.PolynomialWithSugar[T, C, Array[Int]] {
  given factory: Polynomial[T, C] = deferred
  override given ring: Field[C] = factory.ring
  override given pp: PowerProduct = factory.pp
  extension (xs: List[Element[T]]) override def gb(fussy: Boolean, tail: Boolean) = new SugarEngine(fussy, tail)(using pp.relaxed, this).gb(xs*)
}
