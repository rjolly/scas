package scas.polynomial

import scala.collection.parallel.CollectionConverters.*

trait ParallelPolynomial[T, C, M] extends Polynomial[T, C, M] {
  extension (x: T) override def multiplyAndAdd(y: T, z: T) = y.toSeq.par.aggregate(x)({ (l, r) =>
    val (a, b) = r
    l.subtract(a, -b, z)
  }, _ + _)
}
