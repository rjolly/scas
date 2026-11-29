package scas.power.growable

import scas.variable.Variable

trait PowerProduct[N] extends scas.power.convertable.PowerProduct[N] {
  override def newInstance(variables: Variable*): PowerProduct[N]
  def extend(variables: Variable*): Unit
}
