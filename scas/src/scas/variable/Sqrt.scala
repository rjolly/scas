package scas.variable

import scas.prettyprint.Show

case class Sqrt[T : Show](x: T) extends Function.Impl("sqrt", x) {
  override val toMathML = s"<apply><root/>${x.toMathML}</apply>"
}
