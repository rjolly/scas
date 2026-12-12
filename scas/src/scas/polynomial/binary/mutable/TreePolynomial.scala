package scas.polynomial.binary.mutable

import scas.polynomial.binary.TreePolynomial.Element

trait TreePolynomial[C] extends Polynomial[Element[C], C] with scas.polynomial.mutable.TreePolynomial[C, Array[Int]] with scas.polynomial.binary.TreePolynomial[C]
