package scas.variable

import scas.prettyprint.Show

case class Solve[T : Show](equ: T, x: T, n: T) extends Function.Impl("solve", equ, x, n)
