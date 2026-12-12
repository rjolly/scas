package scas.polynomial

import scala.annotation.tailrec

trait ImmutablePolynomial[T, C, M] extends Polynomial[T, C, M] {
  extension (x: T) {
    def subtract(y: T) = x.subtract(pp.one, ring.one, y)
    def multiplyAndAdd(y: T, z: T) = {
      var r = x
      for (a, b) <- y.iterator do r = r.subtract(a, -b, z)
      r
    }
  }
  def normalize(x: T) = abs(x)
  extension (x: T) {
    def reduce(ys: T*) = x.reduce(false, ys*)
    def tailReduce(ys: T*): T = normalize(x.tailReduce(false, ys*))
    def reduceCompletely(tail: Boolean, ys: T*) = normalize(x.reduce(false, tail, ys*))
    final def reduce(strict: Boolean, tail: Boolean, ys: T*): T = if tail then x.reduce(strict, ys*).tailReduce(strict, ys*) else x.reduce(strict, ys*)
    def remainder(ys: T*) = x.reduce(true, true, ys*)

    @tailrec final def reduce(strict: Boolean, ys: T*): T = {
      val xs = x.iterator
      if xs.hasNext then {
        val (s, a) = xs.next()
        ys.find(_.factorOf(s, a, strict)) match {
          case Some(y) => {
            val (t, b) = y.head
            x.subtract(s / t, a, y, b, strict).reduce(strict, ys*)
          }
          case None => x
        }
      } else x
    }

    final def tailReduce(strict: Boolean, ys: T*): T = {
      val xs = x.iterator
      if xs.hasNext then {
        val (s, _) = xs.next()
        if xs.hasNext then {
          val (s, _) = xs.next()
          x.reduce(strict, s, ys*)
        } else x
      } else x
    }

    @tailrec final def reduce(strict: Boolean, m: M, ys: T*): T = {
      val xs = x.iterator(m)
      if xs.hasNext then {
        val (s, a) = xs.next()
        ys.find(_.factorOf(s, a, strict)) match {
          case Some(y) => {
            val (t, b) = y.head
            x.subtract(s / t, a, y, b, strict).reduce(strict, s, ys*)
          }
          case None => {
            if xs.hasNext then {
              val (s, _) = xs.next()
              x.reduce(strict, s, ys*)
            } else x
          }
        }
      } else x
    }

    def subtract(m: M, a: C, y: T, b: C, strict: Boolean): T = x.multiplyRight(b, false).subtract(m, a, y)

    def subtract(m: M, a: C, y: T, b: C) = subtract(m, a, y, b, false)

    def subtract(m: M, c: C, y: T) = x + y.multiply(m, -c)

    def multiplyRight(c: C) = x.multiplyRight(c, false)

    def multiplyRight(c: C, dummy: Boolean) = x.map(a => a * c)

    def map(f: (M, C) => (M, C)): T

    def map(f: C => C): T = x.map((s, a) => (s, f(a)))
  }
}
