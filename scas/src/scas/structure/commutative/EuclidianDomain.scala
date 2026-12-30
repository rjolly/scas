package scas.structure.commutative

import scala.reflect.ClassTag
import scala.annotation.tailrec
import scas.module.ArrayModule
import EuclidianDomain.Module

trait EuclidianDomain[T : ClassTag] extends UniqueFactorizationDomain[T] {
  def gcd(x: T, y: T) = abs(gcd1(x, y))
  @tailrec final def gcd1(x: T, y: T): T = if y.isZero then x else gcd1(y, x % y)
  private given module: Module[T] = new Module[T](using this)(3)
  def egcd(x: T, y: T) = {
    val Array(p, q, r) = module.gcd(Array(x, one, zero), Array(y, zero, one))
    (p, q, r)
  }
}

object EuclidianDomain {
  class Module[T : ClassTag](using EuclidianDomain[T])(dimension: Int) extends ArrayModule[T](dimension) {
    @tailrec final def gcd(x: Array[T], y: Array[T]): Array[T] = if y(0).isZero then x else gcd(y, x - y%* (x(0) / y(0)))
  }
}
