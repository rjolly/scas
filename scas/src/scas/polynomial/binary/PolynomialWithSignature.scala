package scas.polynomial.binary

import scala.compiletime.deferred
import scas.structure.commutative.Field
import scas.polynomial.gb.SignatureEngine
import scas.power.compact.binary.PowerProduct
import PolynomialWithSignature.Element

trait PolynomialWithSignature[T, C] extends Polynomial[Element[T], C] with scas.polynomial.PolynomialWithSignature[T, C, Array[Int]] {
  given factory: Polynomial[T, C] = deferred
  override given ring: Field[C] = factory.ring
  override given pp: PowerProduct = factory.pp
  extension (xs: List[Element[T]]) override def gb(fussy: Boolean, tail: Boolean) = new SignatureEngine(fussy, tail)(using pp.relaxed, this).gb(xs*)
}

object PolynomialWithSignature {
  type Element[T] = scas.polynomial.PolynomialWithSignature.Element[T, Array[Int]]
}
