package scas.polynomial.binary

import scala.compiletime.deferred
import scas.structure.Field
import scas.polynomial.gb.SignatureEngine
import scas.power.compact.binary.PowerProduct
import PolynomialWithSignature.Element

trait PolynomialWithSignature[T, C] extends scas.polynomial.PolynomialWithSignature[T, C, Array[Int]] with Polynomial[Element[T], C] {
  given factory: Polynomial[T, C] = deferred
  override given ring: Field[C] = factory.ring
  override given pp: PowerProduct = factory.pp
  extension (xs: List[Element[T]]) override def gb(fussy: Boolean, tail: Boolean) = new SignatureEngine(fussy, tail)(using pp.relaxed, this).gb(xs*)
}

object PolynomialWithSignature {
  type Element[T] = scas.polynomial.PolynomialWithSignature.Element[T, Array[Int]]
}
