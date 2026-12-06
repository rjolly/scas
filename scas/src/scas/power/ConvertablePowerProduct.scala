package scas.power

import scas.variable.Variable

trait ConvertablePowerProduct[N] extends PowerProduct[Array[N]] {
  def take(n: Int) = newInstance(variables.take(n)*)
  def drop(n: Int) = newInstance(variables.drop(n)*)
  def newInstance(variables: Variable*): ConvertablePowerProduct[N]
  extension (x: Array[N]) {
    def convert(from: ConvertablePowerProduct[N]): Array[N]
    def deg: N
    def get(i: Int): N
  }
}
