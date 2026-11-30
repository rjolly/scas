package scas.polynomial

import scala.compiletime.deferred
import scas.variable.Variable
import scas.power.convertable.PowerProduct

trait ConvertablePolynomial[T, C, N] extends Polynomial[T, C, Array[N]] {
  given pp: PowerProduct[N] = deferred
  def append(s: Variable*) = newInstance(pp.append(s*))
  def rotate(s: Int) = newInstance(pp.rotate(s))
  def newInstance(pp: PowerProduct[N]): ConvertablePolynomial[T, C, N]
  extension (x: T) def convert(from: PowerProduct[N]) = x.map((s, a) => (s.convert(from), a)).sort
  extension (xs: List[T]) {
    def convert(from: PowerProduct[N]): List[T] = xs.map(_.convert(from))
    def primitivize(pe: T) = {
      val s = append(Variable("p"))
      val r = s.rotate(1)
      s.primitivize2(r.primitivize1(xs)(pp, pe))(r.pp).convert(s.pp)
    }
    def primitivize1(from: PowerProduct[N], pe: T) = {
      val p = generator(0)
      gb(xs.convert(from) ++ List(p - pe.convert(from)))
    }
    def primitivize2(from: PowerProduct[N]) = {
      val p = generator(pp.nbvars - 1)
      xs.convert(from).filter(_.headPowerProduct < p.headPowerProduct)
    }
  }
}
