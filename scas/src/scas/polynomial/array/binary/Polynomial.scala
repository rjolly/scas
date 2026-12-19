package scas.polynomial.array.binary

import scala.compiletime.deferred
import scala.reflect.ClassTag
import scas.structure.{Ring, Field}
import scas.power.compact.offset.binary.PowerProduct
import scas.polynomial.ArrayPolynomial
import ArrayPolynomial.Element
import Polynomial.Impl

class Polynomial[C : ClassTag](using Field[C], PowerProduct) extends Impl[C] {
  def this(ring: Field[C], pp: PowerProduct) = this(using summon, ring, pp)
  given instance: Polynomial[C] = this
}

object Polynomial {
  trait Impl[C] extends ArrayPolynomial[C, Int] with scas.polynomial.binary.PolynomialWithGB[Element[C, Int], C] with Ring.Conv[Element[C, Int]] {
    given pp: PowerProduct = deferred
    override def zero(n: Int) = Element(new Array[Int](n * length), Array(ring.one), Array(0))
    override def apply(d: Int) = Element(pp.generator(d), Array(ring.zero), Array(1))
    extension (x: Element[C, Int]) {
      override def add(m: Array[Int], n: Int, c: C) = {
        val Element(s, _, size) = x
        System.arraycopy(m, n * length, s, size(0) * length, length)
        size(0) += 1
      }
      override def add(y: Element[C, Int], n: Int, m: Int) = {
        val Element(s, _, size) = x
        val Element(t, _, _) = y
        val d = m - n
        System.arraycopy(t, n * length, s, size(0) * length, d * length)
        size(0) += d
      }
      override def add(y: Element[C, Int]) = {
        val Element(s, _, Array(x_size)) = x
        val Element(t, _, Array(y_size)) = y
        val r = zero(x_size + y_size)
        var i = 0
        var j = 0
        var i0 = i
        var j0 = j
        while i < x_size && j < y_size do {
          if pp.compare(s, i, t, j) > 0 then {
            if j > j0 then { r.add(y, j0, j); j0 = j }
            i += 1
          } else if pp.compare(s, i, t, j) < 0 then {
            if i > i0 then { r.add(x, i0, i); i0 = i }
            j += 1
          } else {
            if i > i0 then { r.add(x, i0, i); i0 = i }
            if j > j0 then { r.add(y, j0, j); j0 = j }
            i += 1
            j += 1
            i0 = i
            j0 = j
          }
        }
        if i > i0 then { r.add(x, i0, i); i0 = i }
        if j > j0 then { r.add(y, j0, j); j0 = j }
        r.add(x, i)
        r.add(y, j)
        if r.size < x_size + y_size then r.pack else r
      }
      override def apply(n: Int) = {
        val m = pp.empty
        val Element(s, a, _) = x
        System.arraycopy(s, n * length, m, 0, length)
        (m, if n == 0 then a(n) else ring.one)
      }
      def multiply(m: Array[Int]) = {
        val r = zero(x.size)
        val Element(s, _, _) = x
        val Element(t, _, size) = r
        var i = 0
        while i < x.size do {
          pp.multiply(s, i, m, t)
          size(0) += 1
          i += 1
        }
        r
      }
      override def multiply(m: Array[Int], c: C) = {
        val (a, b) = x.partition((s, _) => pp.coprime(s, m))
        a.multiply(m).subtract(m, b)
      }
    }
  }
}
