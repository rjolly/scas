package scas.polynomial.list.parallel

import scas.structure.Ring
import scas.power.PowerProduct
import scas.polynomial.ParallelListPolynomial
import scas.polynomial.ListPolynomial.Element
import Polynomial.Conv

class Polynomial[C : Ring, M : PowerProduct] extends Conv[C, M] {
  given instance: Polynomial[C, M] = this
}

object Polynomial {
  trait Conv[C, M] extends ParallelListPolynomial[C, M] with Ring.Conv[Element[C, M]]
}
