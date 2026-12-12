package scas.util

import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.duration.Duration

extension [U](x: U)
  def unary_~[T](using c: U => T) = c(x)

type Conversion[T] = [X] =>> X => T

type ToFrags[T] = [X] =>> Fragable[X, T]

infix type throws[R, +E <: Exception] = CanThrow[E] ?=> R

def checked[R, E <: Exception](f: R throws E) = {
  given CanThrow[E] = new CanThrow
  f
}

given ExecutionContext = ExecutionContext.global

extension[T](s: Future[T])
  def await = Await.result(s, Duration.Inf)
