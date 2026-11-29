package scas.power.convertable

import scas.math.Numeric

trait ArrayPowerProduct[N : Numeric as numeric] extends PowerProduct[N] with scas.power.ArrayPowerProduct[N] {
  def convert(x: Array[N], from: PowerProduct[N], z: Array[N]) = {
    val index = from.variables.map(a => variables.indexOf(a))
    for i <- 0 until from.nbvars do if from.get(x)(i) > numeric.zero then {
      val c = index(i)
      assert (c > -1)
      z.set(c, from.get(x)(i))
    }
    assert (z.deg >< from.deg(x))
    z
  }
  extension (x: Array[N]) {
    def convert(from: PowerProduct[N]): Array[N] = this.convert(x, from, empty)
  }
}
