package scas.polynomial.binary.mutable

trait Polynomial[T, C] extends scas.polynomial.binary.Polynomial[T, C] with scas.polynomial.mutable.Polynomial[T, C, Array[Int]]
