package scas.polynomial.growable

trait PolynomialWithGB[T, C, N] extends Polynomial[T, C, N] with scas.polynomial.PolynomialWithGB[T, C, Array[N]]
