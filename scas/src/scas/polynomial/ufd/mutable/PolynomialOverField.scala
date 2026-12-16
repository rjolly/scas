package scas.polynomial.ufd.mutable

trait PolynomialOverField[T, C, M] extends PolynomialOverUFD[T, C, M] with scas.polynomial.mutable.PolynomialOverField[T, C, M] with PolynomialOverField.Impl[T, C, M] {
  extension (x: T) override def _divideRight(c: C) = super[PolynomialOverField]._divideRight(x)(c)
}

object PolynomialOverField {
  trait Impl[T, C, M] extends scas.polynomial.ufd.PolynomialOverField[T, C, M]
}
