package scas.scripting

import Parsers.*
import scala.annotation.nowarn
import scas.variable.Variable
import scas.factors.BooleanAlgebra
import scas.residue.growable.BooleanAlgebra.Element

class BAParsers(using BooleanAlgebra.Impl[Element[Int], Int]) extends BooleanRingParsers[Element[Int]] {
  def this(dummy: Boolean) = this(using BooleanAlgebra(0)())
  override given structure: BooleanAlgebra.Impl[Element[Int], Int] = summon
  def variables = structure.ring.pp.variables
  @nowarn("msg=match may not be exhaustive")
  def function: Parser[Element[Int]] = ("mod") ~ ("(" ~> expr) ~ rep("," ~> expr) <~ ")" ^^ {
    case "mod" ~ expr ~ list => structure.mod(expr, list*)
  }
  def generator: Parser[Element[Int]] = Var.parser ^^ { generator(_) }
  def generator(a: Variable) = {
    if variables.contains(a) then structure.generator(variables.indexOf(a))
    else {
      structure.extend(a)
      structure.generator(variables.length - 1)
    }
  }
  def base: Parser[Element[Int]] = BooleanParsers().base ^^ { structure(_) } | function | generator | "(" ~> expr <~ ")"
}
