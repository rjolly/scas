package scas.util

import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.duration.DurationInt
import java.util.concurrent.Executors

extension [U](x: U)
  def unary_~[T](using c: U => T) = c(x)

type Conversion[T] = [X] =>> X => T

type ToFrags[T] = [X] =>> Fragable[X, T]

infix type throws[R, +E <: Exception] = CanThrow[E] ?=> R

def checked[R, E <: Exception](f: R throws E) = {
  given CanThrow[E] = new CanThrow
  f
}

given ExecutionContext = ExecutionContext.fromExecutor(Executors.newVirtualThreadPerTaskExecutor())

extension[T](s: Future[T])
  def await = Await.result(s, 1.seconds)
