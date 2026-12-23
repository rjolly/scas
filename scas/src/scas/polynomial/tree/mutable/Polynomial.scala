package scas.polynomial.tree.mutable

import scas.structure.{Ring, Field}
import scas.structure.commutative.UniqueFactorizationDomain
import scas.power.PowerProduct
import scas.polynomial.mutable.TreePolynomial
import scas.polynomial.TreePolynomial.Element
import Polynomial.Conv

class Polynomial[C : Ring, M : PowerProduct] extends Conv[C, M] {
  given instance: Polynomial[C, M] = this
}

object Polynomial {
  trait Conv[C, M] extends TreePolynomial[C, M] with Ring.Conv[Element[C, M]]

  def apply[C, M](ring: UniqueFactorizationDomain[C], pp: PowerProduct[M]) = new PolynomialOverUFD(using ring, pp)
  def apply[C, M](ring: Field[C], pp: PowerProduct[M]) = new PolynomialOverField(using ring, pp)
  def withGBGCD[C, M](ring: UniqueFactorizationDomain[C], pp: PowerProduct[M]) = new PolynomialWithGB(using ring, pp)
}
