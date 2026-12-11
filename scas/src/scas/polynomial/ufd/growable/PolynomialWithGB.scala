package scas.polynomial.ufd.growable

trait PolynomialWithGB[T[N], C, N] extends PolynomialOverUFD[T[Array[N]], C, N] with scas.polynomial.ufd.convertable.PolynomialWithGB[T, C, N] with scas.polynomial.growable.PolynomialWithGB[T[Array[N]], C, N]
