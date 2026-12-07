package scas.polynomial

import scala.compiletime.deferred
import scas.structure.commutative.UniqueFactorizationDomain
import scas.base.Boolean.given

trait PolynomialOverUFD[T, C, M] extends Polynomial[T, C, M] {
  given ring: UniqueFactorizationDomain[C] = deferred
  override def normalize(x: T) = primitivePart(x)
  extension (x: T) {
    override def factorOf(s: M, a: C, strict: Boolean) = {
      val (t, b) = x.head
      (t | s) && (strict >> (b | a))
    }
    override def reduce(strict: Boolean, tail: Boolean, ys: T*) = super.reduce(x)(strict, tail, ys*)
    override def reduce(m: M, a: C, y: T, b: C, strict: Boolean) = {
      if strict then x.subtract(m, a / b, y) else {
        val c = ring.gcd(a, b)
        val gcd = if b.signum == -c.signum then -c else c
        val (a0, b0) = (a / gcd, b / gcd)
        (x%* b0).subtract(m, a0, y)
      }
    }
    def divideRight(c: C) = x.map((s, a) => (s, a / c))
    def %/ (c: C) = x.divideRight(c)
  }
  def content(x: T) = {
    val c = x.iterator.foldLeft(ring.zero) { (l, r) =>
      val (_, a) = r
      ring.gcd(l, a)
    }
    if x.signum < 0 then -c else c
  }
  def contentAndPrimitivePart(x: T) = {
    if x.isZero then (ring.zero, zero) else {
      val c = content(x)
      (c, x%/ c)
    }
  }
  def primitivePart(x: T) = { val (c, p) = contentAndPrimitivePart(x) ; p }
}
