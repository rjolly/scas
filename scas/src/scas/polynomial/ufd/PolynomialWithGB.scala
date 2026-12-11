package scas.polynomial.ufd

import scala.reflect.ClassTag
import scas.power.{PowerProduct, ModifiedPOT}
import scas.structure.commutative.UniqueFactorizationDomain
import scas.module.Array
import scas.base.BigInteger
import BigInteger.given

trait PolynomialWithGB[T[M], C, M](using ClassTag[T[M]]) extends PolynomialOverUFD[T[M], C, M] with scas.polynomial.PolynomialWithGB[T[M], C, M] {
  given module: Module[T, C, M] = new Module(using this)("c", 3)
  def embedding(name: String, dimension: Int) = newInstance(new ModifiedPOT(pp)(name, dimension))
  def newInstance: [M] => (PowerProduct[M]) => PolynomialWithGB[T, C, M]
  def gcd(x: T[M], y: T[M]) = if x.isZero then y else {
    val (a, p) = contentAndPrimitivePart(x)
    val (b, q) = contentAndPrimitivePart(y)
    val list = module.gb(
      Array(p, 1, 0),
      Array(q, 0, 1)
    )
    val Array(_, u, v) = list.last
    primitivePart(p / v)%* ring.gcd(a, b)
  }

  extension (ring: UniqueFactorizationDomain[C]) override def apply(s: T[M]*): PolynomialWithGB[T, C, M] = {
    same(s*)
    this
  }
}
