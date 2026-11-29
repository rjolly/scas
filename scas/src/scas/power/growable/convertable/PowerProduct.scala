package scas.power.growable.convertable

import scas.variable.Variable

trait PowerProduct[N] extends scas.power.growable.PowerProduct[Array[N]] with scas.power.convertable.PowerProduct[N] {
  override def newInstance(variables: Variable*): PowerProduct[N]
}
