package scas.polynomial.mutable

import scala.collection.parallel.CollectionConverters.*
import scas.util.checked

trait ParallelPolynomial[T, C, M] extends scas.polynomial.ParallelPolynomial[T, C, M] with Polynomial[T, C, M] {
  extension (x: T) final override def multiplyAndAdd(y: T, z: T) = checked {
    y.toSeq.par.aggregate(() => modifiable(x))({ (l, r) =>
    val (a, b) = r
    val k = l()._subtract(a, -b, z)
    () => k
  }, { (a, b) =>
    val s = a()._subtract(pp.one, -ring.one, b())
    () => s
  })()
  }
}
