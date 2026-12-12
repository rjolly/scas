package scas.polynomial.ufd.mutable

trait PolynomialOverField[T, C, M] extends PolynomialOverUFD[T, C, M] with scas.polynomial.mutable.PolynomialOverField[T, C, M] with scas.polynomial.ufd.PolynomialOverField[T, C, M]
