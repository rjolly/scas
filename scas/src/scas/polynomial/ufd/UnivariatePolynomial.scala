package scas.polynomial.ufd

import scala.reflect.ClassTag
import scala.annotation.tailrec
import scas.structure.commutative.{EuclidianDomain, Field}
import scas.power.PowerProduct
import scas.polynomial.PolynomialWithRepr
import PolynomialWithRepr.Element
import UnivariatePolynomial.WithRepr

trait UnivariatePolynomial[T : ClassTag, C, M] extends PolynomialWithModInverse[T, C, M] with EuclidianDomain[T] {
  override def gcd(x: T, y: T) = normalize(gcd1(x, y))
  @tailrec final def gcd1(x: T, y: T): T = if y.isZero then x else gcd1(y, x.reduce(y))
  given s: WithRepr[T, C, M] = new WithRepr(using this)(2)
  override def egcd(x: T, y: T) = {
    val (p, e) = s.gcd(s(x, 0), s(y, 1))
    (p, e(0), e(1))
  }
  extension (x: T) def modInverse(mods: T*) = {
    assert (mods.length == 1)
    val (p, q, _) = egcd(x, mods(0))
    assert (p.isUnit)
    q / p
  }
}

object UnivariatePolynomial {
  class WithRepr[T : ClassTag, C, M](using UnivariatePolynomial[T, C, M])(val dimension: Int) extends PolynomialWithRepr[T, C, M] with UnivariatePolynomial[Element[T], C, M] {
    override given factory: UnivariatePolynomial[T, C, M] = summon
    override given ring: Field[C] = factory.ring
    override given pp: PowerProduct[M] = factory.pp
  }
}
