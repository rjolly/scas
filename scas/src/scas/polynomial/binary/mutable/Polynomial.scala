package scas.polynomial.binary.mutable

trait Polynomial[T, C] extends scas.polynomial.mutable.PolynomialOverField[T, C, Array[Int]] with scas.polynomial.binary.Polynomial[T, C]
