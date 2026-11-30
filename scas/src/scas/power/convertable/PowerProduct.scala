package scas.power.convertable

import scas.variable.Variable

trait PowerProduct[N] extends scas.power.PowerProduct[Array[N]] {
  def append(s: Variable*) = newInstance((variables ++ s)*)
  def rotate(s: Int) = newInstance(variables.zipWithIndex.map((_, n) => variables((n - s + nbvars) % nbvars))*)
  def take(n: Int) = newInstance(variables.take(n)*)
  def drop(n: Int) = newInstance(variables.drop(n)*)
  def newInstance(variables: Variable*): PowerProduct[N]
  extension (x: Array[N]) {
    def convert(from: PowerProduct[N]): Array[N]
    def deg: N
    def get(i: Int): N
  }
}
