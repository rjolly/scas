package scas.polynomial.mutable

trait Polynomial[T, C, M] extends scas.polynomial.ImmutablePolynomial[T, C, M] {
  def unmodifiable(x: T): T
  def modifiable(x: T): T
  extension (x: T) {
    final override def subtract(y: T) = unmodifiable(super.subtract(modifiable(x))(y))

    final override def multiplyAndAdd(y: T, z: T) = unmodifiable(super.multiplyAndAdd(modifiable(x))(y, z))

    final override def reduce(ys: T*) = unmodifiable(super.reduce(modifiable(x))(ys*))

    final override def tailReduce(ys: T*) = unmodifiable(super.tailReduce(modifiable(x))(ys*))

    final override def reduceCompletely(tail: Boolean, ys: T*) = unmodifiable(super.reduceCompletely(modifiable(x))(tail, ys*))

    final override def remainder(ys: T*) = unmodifiable(super.remainder(modifiable(x))(ys*))

    final override def subtract(m: M, a: C, y: T, b: C) = unmodifiable(super.subtract(modifiable(x))(m, a, y, b))
  }
}
