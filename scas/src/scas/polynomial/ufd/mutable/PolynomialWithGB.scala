package scas.polynomial.ufd.mutable

trait PolynomialWithGB[T[M], C, M] extends PolynomialOverUFD[T[M], C, M] with scas.polynomial.mutable.PolynomialWithGB[T[M], C, M] with scas.polynomial.ufd.PolynomialWithGB[T, C, M]
