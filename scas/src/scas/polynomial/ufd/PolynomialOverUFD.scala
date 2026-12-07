package scas.polynomial.ufd

import scala.annotation.tailrec
import scas.factors.Squarefree
import scas.structure.commutative.UniqueFactorizationDomain
import scas.base.BigInteger.given

trait PolynomialOverUFD[T, C, M] extends scas.polynomial.PolynomialOverUFD[T, C, M] with UniqueFactorizationDomain[T] {
  given factors: Squarefree.Impl[T, C, M] = new Squarefree(using this)
  extension (x: T) {
    def divideAndRemainder(y: T) = {
      if y.isZero then throw new ArithmeticException("Polynomial divide by zero")
      else if x.isZero then (zero, x)
      else {
        val (s, _) = x.head
        x.divideAndRemainder(s, zero, y)
      }
    }
    @tailrec final def divideAndRemainder(m: M, q: T, y: T): (T, T) = {
      val xs = x.iterator(m)
      if xs.hasNext then {
        val (s, a) = xs.next()
        if y.factorOf(s, a, true) then {
          val (t, b) = y.head
          val c = this(s / t, a / b)
          (x - c * y).divideAndRemainder(s, c + q, y)
        } else if xs.hasNext then {
          val (s, _) = xs.next()
          x.divideAndRemainder(s, q, y)
        } else (q, x)
      } else (q, x)
    }
    def coefficients(y: T): List[T] = coefficients(y, List.empty)
    @tailrec final def coefficients(y: T, a: List[T]): List[T] = if x.isZero then a else {
      val (q, r) = x.divideAndRemainder(y)
      q.coefficients(y, a ++ List(r))
    }
    def derivative(y: T) = x.coefficients(y).zipWithIndex.foldLeft(zero) { (l, r) =>
      val (p, n) = r
      l + (if n == 0 then zero else fromInt(n) * p * y \ (n - 1))
    }
    def substitute(y: T, z: T) = x.coefficients(y).zipWithIndex.foldLeft(zero) { (l, r) =>
      val (p, n) = r
      l + p * z \ n
    }
  }
  def factorize(x: T) = {
    val (c, p) = contentAndPrimitivePart(x)
    factors(p) * ring.factorize(c).map((a, b) => (this(a), b))
  }
  def squarefree(x: T) = x / generators.foldLeft(x)((l, r) => gcd(l, x.derivative(r)))

  extension (ring: UniqueFactorizationDomain[C]) def apply(s: T*) = {
    same(s*)
    this
  }
}
