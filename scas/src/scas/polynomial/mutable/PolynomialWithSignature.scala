package scas.polynomial.mutable

import scala.compiletime.deferred
import scas.polynomial.PolynomialWithSignature.Element

trait PolynomialWithSignature[T, C, M] extends Polynomial[Element[T, M], C, M] with scas.polynomial.PolynomialWithSignature[T, C, M] {
  given factory: Polynomial[T, C, M] = deferred
  import module.{max, pp2pot}
  def modifiable(x: Element[T, M]) = {
    val (p, e) = x
    (factory.modifiable(p), e)
  }
  extension (x: Element[T, M]) {
    override def _normalize = {
      val (p, e) = x
      (p._normalize, e)
    }
    override def _subtract(m: M, c: C, y: Element[T, M]) = {
      val (p, e) = x
      val (q, f) = y
      (p._subtract(m, c, q), max(e, f * m))
    }
    override def map(f: C => C) = {
      val (p, e) = x
      (p.map(a => f(a)), e)
    }
  }
}
