package scas.polynomial.binary

import scala.compiletime.deferred
import scala.annotation.targetName
import scas.power.compact.binary.PowerProduct
import scas.base.BigInteger.given

trait Polynomial[T, C] extends scas.polynomial.PolynomialOverField[T, C, Array[Int]] {
  given pp: PowerProduct = deferred
  def apply(d: Int): T = this(pp.generator(d), ring.zero)
  override def normalize(x: T) = x
  override final def s_polynomial(x: T, y: T) = {
    if x.isDefining then {
      if y.isDefining then ???
      else y%* pp.generator(x.index)
    } else {
      if y.isDefining then x%* pp.generator(y.index)
      else super.s_polynomial(x, y)
    }
  }
  extension (x: T) {
    def defining = this(x.index)
    def index = super.headPowerProduct(x).dependencyOnVariables(0)
    def isDefining = !x.isZero && x.headCoefficient.isZero
    override final def headPowerProduct = {
      val m = pp.relaxed.convert(super.headPowerProduct(x))(pp)
      if x.isDefining then pp.relaxed.\(m)(2) else m
    }
    @targetName("coef") override final def coefficient(y: T) = this(x.coefficient(super.headPowerProduct(y)))
    override def coefficient(m: Array[Int]) = super.coefficient(x)(m)
    override def degree = if x.isDefining then super.degree(x) * 2 else super.degree(x)
    override final def reduce(ys: T*) = {
      if x.isDefining then x
      else super.reduce(x)(ys.filterNot(_.isDefining)*)
    }
    override final def tailReduce(ys: T*) = {
      if x.isDefining then x
      else super.tailReduce(x)(ys.filterNot(_.isDefining)*)
    }
    override final def mainReduce(tail: Boolean, ys: T*) = {
      if x.isDefining then x
      else super.mainReduce(x)(tail, ys.filterNot(_.isDefining)*)
    }
    override final def remainder(ys: T*) = {
      if x.isDefining then x
      else super.remainder(x)(ys.filterNot(_.isDefining)*)
    }
    @targetName("ppMultiplyRight") override def %* (m: Array[Int]) = x.multiply(m, ring.one)
    override def multiply(m: Array[Int], c: C) = {
      val (a, b) = x.partition((s, _) => pp.coprime(s, m))
      a.multiply(m, c, false).subtract(m, b)
    }
    def multiply(m: Array[Int], c: C, dummy: Boolean) = super.multiply(x)(m, c)
    def subtract(m: Array[Int], y: T): T = {
      y.iterator.foldLeft(x) { (l, r) =>
        val (s, a) = r
        l + this(s * m, a)
      }
    }
  }
}
