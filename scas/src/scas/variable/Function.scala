package scas.variable

import scas.prettyprint.Show
import Show.given

case class Function[T : Show](name: String, parameters: T*) extends Function.Impl(name, parameters*)

object Function {
  trait Impl[T : Show](name: String, parameters: T*) extends Variable {
    override val toString = s"$name(${parameters.toList.show(false)})"
    val toMathML = s"<apply><ci>${name.toMathML}</ci>${parameters.toList.toMathML(false)}</apply>"
  }
}
