package scas.polynomial.ufd.growable

trait PolynomialOverFieldWithGB[T[N], C, N] extends PolynomialWithGB[T, C, N] with PolynomialWithModInverse[T[Array[N]], C, N] with scas.polynomial.ufd.convertable.PolynomialOverFieldWithGB[T, C, N] with scas.polynomial.growable.PolynomialOverFieldWithGB[T[Array[N]], C, N]
