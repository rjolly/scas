package scas.polynomial.mutable

import scala.annotation.tailrec
import scas.base.BigInteger.given
import scas.util.{throws, checked}

trait Polynomial[T, C, M] extends scas.polynomial.Polynomial[T, C, M] {
  def modifiable(x: T): T
  extension (x: T) {
    override def subtract(y: T) = checked {
      modifiable(x)._subtract(pp.one, ring.one, y)
    }

    override def multiplyAndAdd(y: T, z: T) = checked {
      var r = modifiable(x)
      for (a, b) <- y.iterator do r = r._subtract(a, -b, z)
      r
    }

    override def reduce(ys: T*) = checked {
      modifiable(x)._reduce(false, ys*)
    }

    override def tailReduce(ys: T*) = checked {
      modifiable(x)._tailReduce(false, ys*)._normalize
    }

    override def mainReduce(tail: Boolean, ys: T*) = checked {
      modifiable(x)._reduce(false, tail, ys*)._normalize
    }

    def _normalize: T throws UnsupportedOperationException = x._abs

    def _abs: T throws UnsupportedOperationException = x._multiplyRight(ring.fromInt(x.signum))

    final def _reduce(strict: Boolean, tail: Boolean, ys: T*): T throws UnsupportedOperationException = if tail then x._reduce(strict, ys*)._tailReduce(strict, ys*) else x._reduce(strict, ys*)

    override def remainder(ys: T*) = checked {
      modifiable(x)._reduce(true, true, ys*)
    }

    @tailrec final def _reduce(strict: Boolean, ys: T*): T throws UnsupportedOperationException = {
      val xs = x.iterator
      if xs.hasNext then {
        val (s, a) = xs.next()
        ys.find(_.factorOf(s, a, strict)) match {
          case Some(y) => {
            val (t, b) = y.head
            x._reduce(s / t, a, y, b, strict)._reduce(strict, ys*)
          }
          case None => x
        }
      } else x
    }

    final def _tailReduce(strict: Boolean, ys: T*): T throws UnsupportedOperationException = {
      val xs = x.iterator
      if xs.hasNext then {
        val (s, _) = xs.next()
        if xs.hasNext then {
          val (s, _) = xs.next()
          x._reduce(strict, s, ys*)
        } else x
      } else x
    }

    @tailrec final def _reduce(strict: Boolean, m: M, ys: T*): T throws UnsupportedOperationException = {
      val xs = x.iterator(m)
      if xs.hasNext then {
        val (s, a) = xs.next()
        ys.find(_.factorOf(s, a, strict)) match {
          case Some(y) => {
            val (t, b) = y.head
            x._reduce(s / t, a, y, b, strict)._reduce(strict, s, ys*)
          }
          case None => {
            if xs.hasNext then {
              val (s, _) = xs.next()
              x._reduce(strict, s, ys*)
            } else x
          }
        }
      } else x
    }

    def _reduce(m: M, a: C, y: T, b: C, strict: Boolean): T throws UnsupportedOperationException = x._multiplyRight(b)._subtract(m, a, y)

    override def reduce(m: M, a: C, y: T, b: C): T = checked {
      modifiable(x)._reduce(m, a, y, b, false)
    }

    def _subtract(m: M, c: C, y: T): T throws UnsupportedOperationException

    override def multiplyRight(c: C) = checked {
      modifiable(x)._multiplyRight(c)
    }

    def _multiplyRight(c: C): T throws UnsupportedOperationException = x.map(a => a * c)

    def map(f: C => C): T throws UnsupportedOperationException
  }
}
