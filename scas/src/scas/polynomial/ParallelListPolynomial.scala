package scas.polynomial

import scala.collection.mutable.ListBuffer
import ListPolynomial.Element
import ox.flow.Flow

trait ParallelListPolynomial[C, M] extends ListPolynomial[C, M] {
  val level = Runtime.getRuntime().availableProcessors()
  extension (x: Element[C, M]) {
    override def map(f: (M, C) => (M, C)) = {
      val res = new ListBuffer[(M, C)]
      Flow.fromIterable(x).mapPar(level)((m, c) => f(m, c)).runForeach { (m, c) =>
        if !c.isZero then res += ((m, c))
      }
      res.toList
    }
  }
}
