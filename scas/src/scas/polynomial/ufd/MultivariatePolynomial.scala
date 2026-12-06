package scas.polynomial.ufd

import scala.compiletime.deferred
import scas.polynomial.ConvertablePolynomial
import scas.power.{ConvertablePowerProduct as PowerProduct}
import scas.structure.commutative.UniqueFactorizationDomain

trait MultivariatePolynomial[T[C], C, N] extends PolynomialOverUFD[T[C], C, Array[N]] with ConvertablePolynomial[T[C], C, N] {
  given pp: PowerProduct[N] = deferred
  lazy val d = newInstance(pp.drop(1))
  given s: MultivariatePolynomial[T, T[C], N] = newInstance(d, pp.take(1))
  def newInstance: [C] => (UniqueFactorizationDomain[C], PowerProduct[N]) => MultivariatePolynomial[T, C, N]
  override def newInstance(pp: PowerProduct[N]): MultivariatePolynomial[T, C, N] = newInstance(ring, pp)
  def gcd1(x: T[C], y: T[C]): T[C]
  def gcd(x: T[C], y: T[C]) = if pp.nbvars > 1 then {
    s.gcd(x.convertTo, y.convertTo).convertFrom
  } else {
    val (a, p) = contentAndPrimitivePart(x)
    val (b, q) = contentAndPrimitivePart(y)
    primitivePart(gcd1(p, q))%* ring.gcd(a, b)
  }
  extension (x: T[C]) def convertTo: T[T[C]] = x.iterator.foldLeft(s.zero) { (l, r) =>
    val (m, c) = r
    val t = m.projection(0)
    l + s(s.pp.convert(t)(pp), d(d.pp.convert(m / t)(pp), c))
  }
  extension (x: T[T[C]]) def convertFrom: T[C] = x.iterator.foldLeft(zero) { (l, r) =>
    val (m, c) = r
    l + c.convert(d.pp)%* m.convert(s.pp)
  }
}
